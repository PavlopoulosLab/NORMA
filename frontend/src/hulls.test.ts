import { expect, test, vi } from 'vitest'
import { convexHull, hexToRgba, inflateHull } from './hulls'

type Pt = { x: number; y: number }

test('convexHull drops interior points and keeps counter-clockwise corners', () => {
  const pts = [
    { x: 0, y: 0 },
    { x: 2, y: 0 },
    { x: 2, y: 2 },
    { x: 0, y: 2 },
    { x: 1, y: 1 },
    { x: 1, y: 0.5 },
  ]
  const hull = convexHull(pts)
  expect(hull).toHaveLength(4)
  expect(hull.map((p: Pt) => `${p.x},${p.y}`)).toEqual(['0,0', '2,0', '2,2', '0,2'])
})

test('convexHull leaves fewer than three points alone', () => {
  expect(convexHull([{ x: 1, y: 1 }])).toEqual([{ x: 1, y: 1 }])
  expect(convexHull([])).toEqual([])
})

function pointInPolygon(pt: Pt, poly: Pt[]) {
  let inside = false
  for (let i = 0, j = poly.length - 1; i < poly.length; j = i++) {
    const a = poly[i],
      b = poly[j]
    if (a.y > pt.y === b.y > pt.y) continue
    if (pt.x < ((b.x - a.x) * (pt.y - a.y)) / (b.y - a.y) + a.x) inside = !inside
  }
  return inside
}

// True when the whole disc of radius r around c lies inside the polygon.
function discInside(c: Pt, r: number, poly: Pt[]) {
  if (!pointInPolygon(c, poly)) return false
  for (let k = 0; k < 72; k++) {
    const t = (k / 72) * 2 * Math.PI
    if (!pointInPolygon({ x: c.x + Math.cos(t) * r, y: c.y + Math.sin(t) * r }, poly)) return false
  }
  return true
}

function area(poly: Pt[]) {
  let s = 0
  for (let i = 0; i < poly.length; i++) {
    const a = poly[i],
      b = poly[(i + 1) % poly.length]
    s += a.x * b.y - b.x * a.y
  }
  return Math.abs(s) / 2
}

test('inflateHull pads a square by at least the padding on every side, and not much more', () => {
  const square = [
    { x: -1, y: -1 },
    { x: 1, y: -1 },
    { x: 1, y: 1 },
    { x: -1, y: 1 },
  ]
  const big = inflateHull(square, 2)
  square.forEach((p) => expect(discInside(p, 1.99, big)).toBe(true))
  expect(pointInPolygon({ x: 3.2, y: 0 }, big)).toBe(false)
  expect(pointInPolygon({ x: 0, y: -3.2 }, big)).toBe(false)
})

test('three collinear group members get a padded capsule, not a zero-area sliver', () => {
  // one row of a grid layout: convexHull collapses to the two end points
  const row = [
    { x: 0, y: 0 },
    { x: 100, y: 0 },
    { x: 200, y: 0 },
  ]
  const hull = convexHull(row)
  expect(hull).toHaveLength(2)
  const shape = inflateHull(hull, 40)
  expect(area(shape)).toBeGreaterThan(200 * 80)
  row.forEach((p) => expect(discInside(p, 39, shape)).toBe(true))
})

test('coincident group members get a padded circle', () => {
  const same = [
    { x: 5, y: 5 },
    { x: 5, y: 5 },
    { x: 5, y: 5 },
  ]
  const shape = inflateHull(convexHull(same), 30)
  expect(discInside({ x: 5, y: 5 }, 29, shape)).toBe(true)
})

test('a nearly straight group keeps its nodes fully inside the padded hull', () => {
  const r = 20
  const pad = 30
  const nodes = [
    { x: 0, y: 0 },
    { x: 150, y: 2 },
    { x: 300, y: 0 },
  ]
  const shape = inflateHull(convexHull(nodes), pad + r)
  nodes.forEach((n) => expect(discInside(n, r + pad - 1, shape)).toBe(true))
})

test('inflateHull pads a clockwise hull outward as well', () => {
  const cw = [
    { x: -1, y: 1 },
    { x: 1, y: 1 },
    { x: 1, y: -1 },
    { x: -1, y: -1 },
  ]
  const big = inflateHull(cw, 2)
  cw.forEach((p) => expect(discInside(p, 1.99, big)).toBe(true))
})

test('hexToRgba', () => {
  expect(hexToRgba('#ff8000', 0.5)).toBe('rgba(255,128,0,0.5)')
  expect(hexToRgba('#zz', 1)).toBe('rgba(0,0,0,1)')
})

test('hexToRgba parses every color form sanitizeColor accepts', () => {
  expect(hexToRgba('#0f0', 0.25)).toBe('rgba(0,255,0,0.25)')
  expect(hexToRgba('#f008', 1)).toBe('rgba(255,0,0,0.5333)')
  expect(hexToRgba('#00ff0080', 0.5)).toBe('rgba(0,255,0,0.251)')
  expect(hexToRgba('rgb(255,0,0)', 0.25)).toBe('rgba(255,0,0,0.25)')
  expect(hexToRgba('rgba(0, 0, 255, 0.5)', 0.5)).toBe('rgba(0,0,255,0.25)')
  expect(hexToRgba('rgb(100%,50%,0%)', 1)).toBe('rgba(255,128,0,1)')
})

test('hexToRgba resolves named and hsl() colors through the canvas', () => {
  // jsdom has no canvas, so stand in for the browser's fillStyle normalization
  const known: Record<string, string> = {
    blue: '#0000ff',
    'hsl(120, 100%, 50%)': '#00ff00',
    'hsla(0, 100%, 50%, 0.5)': 'rgba(255, 0, 0, 0.5)',
  }
  const spy = vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockImplementation(() => {
    let style = '#000000'
    return {
      get fillStyle() {
        return style
      },
      set fillStyle(v: string) {
        if (/^#[0-9a-f]{6}$/i.test(v)) style = v
        else if (v in known) style = known[v]
      },
    } as unknown as CanvasRenderingContext2D
  })
  try {
    expect(hexToRgba('blue', 0.25)).toBe('rgba(0,0,255,0.25)')
    expect(hexToRgba('hsl(120, 100%, 50%)', 0.25)).toBe('rgba(0,255,0,0.25)')
    expect(hexToRgba('hsla(0, 100%, 50%, 0.5)', 0.5)).toBe('rgba(255,0,0,0.25)')
    expect(hexToRgba('notacolor', 1)).toBe('rgba(0,0,0,1)')
  } finally {
    spy.mockRestore()
  }
})

test('inflateHull adds no stray loops for rows of nodes at any angle', () => {
  // nearly straight hulls (rows at arbitrary angles, after zoom and pan) must
  // not turn rounding noise into a full extra circle around a corner
  let bad = 0
  for (let k = 0; k < 2000; k++) {
    const angle = (k * 0.6180339887 * Math.PI) % Math.PI
    const count = 3 + (k % 5)
    const zoom = 0.37 + (k % 7) * 0.41,
      panX = 13.7 * (k % 11),
      panY = -9.3 * (k % 13)
    const pts = Array.from({ length: count }, (_, i) => ({
      x: i * 40 * Math.cos(angle) * zoom + panX,
      y: i * 40 * Math.sin(angle) * zoom + panY,
    }))
    const hull = convexHull(pts)
    const out = inflateHull(hull, 12)
    // the corner arcs sweep one full turn in total: at most 16 steps plus one
    // extra point per corner
    if (out.length > 16 + 2 * hull.length) bad++
  }
  expect(bad).toBe(0)
})
