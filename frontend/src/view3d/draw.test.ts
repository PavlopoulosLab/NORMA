import { afterEach, expect, test } from 'vitest'
import { cy } from '../cy'
import { el3, net3d } from './state'
import { drawScene3d } from './draw'

afterEach(() => {
  cy.elements().remove()
})

test('the floor axes of an export follow the export camera', () => {
  cy.add({ group: 'nodes', data: { id: 'a' }, position: { x: 0, y: 0 } })
  net3d.pos = new Map([['a', [0, 0, 0]]])
  net3d.cacheDirty = true
  ;(el3('grid3d') as HTMLInputElement).checked = true
  // the screen camera was panned away; the export frames the network itself
  net3d.cam = { yaw: 0.6, pitch: 0.35, dist: 900, tx: 400, ty: 0, tz: 300 }
  const lines: unknown[][] = []
  const painter = new Proxy(
    {},
    {
      get:
        (_, key) =>
        (...args: unknown[]) => {
          if (key === 'line') lines.push(args)
        },
    }
  )
  drawScene3d(painter, 800, 600, { cam: { ...net3d.cam, tx: 0, ty: 0, tz: 0 }, pixelScale: 1 })
  // the axes start at the camera target, the middle of the picture
  const xAxis = lines.find((l) => l[4] === '#e05252') as number[]
  expect(xAxis[0]).toBeCloseTo(400)
  expect(xAxis[1]).toBeCloseTo(300)
})
