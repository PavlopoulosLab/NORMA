import { expect, test } from 'vitest'
import { normalizeSpacing } from './metrics'

type Pos = Record<string, { x: number; y: number }>

function gridLayout(side: number, step: number): Pos {
  const pos: Pos = {}
  for (let i = 0; i < side; i++)
    for (let j = 0; j < side; j++) pos[`n${i * side + j}`] = { x: i * step, y: j * step }
  return pos
}

test('normalizeSpacing sets the neighbour distance on a small grid', () => {
  const out = normalizeSpacing(gridLayout(20, 3), 64)
  expect(Math.hypot(out.n1.x - out.n0.x, out.n1.y - out.n0.y)).toBeCloseTo(64, 6)
})

test('normalizeSpacing measures neighbours among all nodes on large layouts', () => {
  // 10,000 nodes: above the 1500-node sampling threshold.
  const out = normalizeSpacing(gridLayout(100, 7), 64)
  expect(Math.hypot(out.n1.x - out.n0.x, out.n1.y - out.n0.y)).toBeCloseTo(64, 6)
})

test('normalizeSpacing ignores coincident nodes on large layouts', () => {
  const pos = gridLayout(50, 2)
  for (let i = 0; i < 2500; i++) pos[`dup${i}`] = { ...pos[`n${i}`] }
  const out = normalizeSpacing(pos, 40)
  expect(Math.hypot(out.n1.x - out.n0.x, out.n1.y - out.n0.y)).toBeCloseTo(40, 6)
})

test('normalizeSpacing grid search matches a brute-force search on random layouts', () => {
  let seed = 7
  const rand = () => (seed = (seed * 16807) % 2147483647) / 2147483647
  for (const [w, h] of [
    [1000, 1000],
    [5000, 3],
  ]) {
    const pos: Pos = {}
    for (let i = 0; i < 4000; i++) pos[`n${i}`] = { x: rand() * w, y: rand() * h }
    const ids = Object.keys(pos)
    const k = Math.ceil(ids.length / 1500)
    const nn = ids
      .filter((_, i) => i % k === 0)
      .map((a) => {
        let best = Infinity
        for (const b of ids) {
          if (b !== a) best = Math.min(best, Math.hypot(pos[a].x - pos[b].x, pos[a].y - pos[b].y))
        }
        return best
      })
      .sort((a, b) => a - b)
    const expected = 10 / nn[Math.floor(nn.length / 2)]
    const out = normalizeSpacing(pos, 10)
    expect(out.n5.x / pos.n5.x).toBeCloseTo(expected, 9)
  }
})

test('normalizeSpacing stays fast and right when a few nodes are far away', () => {
  // 60,000 nodes in a unit square plus one far node: before, the far node
  // stretched the search grid until the whole cluster sat in one cell, so
  // every query scanned all of them (0.8 s here, seconds on slower machines)
  let seed = 1
  const rnd = () => (seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0) / 4294967296
  const cluster: Pos = {}
  for (let i = 0; i < 60000; i++) cluster[`c${i}`] = { x: rnd(), y: rnd() }
  const expected = normalizeSpacing(cluster, 64).c0.x / cluster.c0.x
  const t = performance.now()
  const out = normalizeSpacing({ ...cluster, far: { x: 1e7, y: 0 } }, 64)
  expect(performance.now() - t).toBeLessThan(400)
  // the far node barely moves the median neighbour distance (the sample of
  // query nodes shifts by one, so allow 2%)
  expect(Math.abs(out.c0.x / cluster.c0.x / expected - 1)).toBeLessThan(0.02)
})
