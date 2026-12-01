import { afterEach, expect, test, vi } from 'vitest'
import { cy } from '../cy'
import { el3, net3d } from './state'
import { animatePositions3d, runLayout3d } from './layouts'
import { moveCamera3d } from './camera'
import { capture3d, reset3dForNewData, restore3d } from './tab'

// fr3d.cancel makes the next fr3d run behave like a worker job that was stopped
const fr3d = vi.hoisted(() => ({ cancel: false }))
vi.mock('../export/dialog', async (importOriginal) => {
  const mod = await importOriginal<typeof import('../export/dialog')>()
  return {
    ...mod,
    fr3dAsync: (...args: Parameters<typeof mod.fr3dAsync>) => {
      if (!fr3d.cancel) return mod.fr3dAsync(...args)
      args[3](0.5)
      return Promise.resolve(null)
    },
  }
})

afterEach(() => {
  fr3d.cancel = false
  vi.useRealTimers()
  vi.unstubAllGlobals()
  cy.elements().remove()
})

// animation frames run only when flushed, each one at the end of its animation
function frames() {
  const queue: FrameRequestCallback[] = []
  vi.stubGlobal('requestAnimationFrame', (cb: FrameRequestCallback) => queue.push(cb))
  return () => {
    // a few rounds: Cytoscape's own render loop asks for frames forever
    for (let round = 0; round < 3; round++)
      queue.splice(0).forEach((cb) => cb(performance.now() + 1000))
  }
}

const cam0 = { yaw: 0.6, pitch: 0.35, dist: 900, tx: 0, ty: 0, tz: 0 }

const button = () => el3('btnRun3d') as HTMLButtonElement

test('switching to a laid-out view during a 3D layout leaves Run usable', async () => {
  cy.elements().remove()
  net3d.active = false
  const run = runLayout3d('fr3d')
  expect(button().disabled).toBe(true)
  // view B already has its 3D layout: restore3d only renders it
  restore3d({ pos: {}, hasLayout: true })
  await run
  expect(button().disabled).toBe(false)
})

test('new data during a 3D layout leaves Run usable and clears the busy note', async () => {
  cy.elements().remove()
  net3d.active = false
  const run = runLayout3d('fr3d')
  const status = document.getElementById('layout3dStatus') as HTMLElement
  status.innerHTML = '<div class="note busy">Computing the 3D layout…</div>'
  reset3dForNewData()
  await run
  expect(button().disabled).toBe(false)
  expect(status.textContent).toBe('')
})

test('a 3D layout whose worker job is stopped clears its busy note', async () => {
  cy.elements().remove()
  cy.add(
    Array.from({ length: 301 }, (_, i) => ({ group: 'nodes' as const, data: { id: 'n' + i } }))
  )
  fr3d.cancel = true
  await runLayout3d('fr3d')
  const status = document.getElementById('layout3dStatus') as HTMLElement
  expect(status.textContent).toBe('')
  expect(button().disabled).toBe(false)
})

test('node and camera animations stop at a view switch', () => {
  const flush = frames()
  restore3d({ pos: { a: [0, 0, 0] }, cam: { ...cam0 }, hasLayout: true })
  animatePositions3d({ a: [100, 0, 0] })
  moveCamera3d({ tx: 500 })
  restore3d({ pos: { a: [7, 7, 7] }, cam: { ...cam0 }, hasLayout: true })
  flush()
  expect(net3d.pos.get('a')).toEqual([7, 7, 7])
  expect(net3d.cam).toEqual(cam0)
})

test('a view captured mid-animation is saved as finished', () => {
  frames()
  restore3d({ pos: { a: [0, 0, 0] }, cam: { ...cam0 }, hasLayout: true })
  animatePositions3d({ a: [100, 0, 0] })
  moveCamera3d({ tx: 500 })
  const saved = capture3d()
  expect((saved.pos as Record<string, number[]>).a).toEqual([100, 0, 0])
  expect(saved.cam.tx).toBe(500)
})

test('turning the view during a camera move keeps the turn', () => {
  const flush = frames()
  restore3d({ pos: {}, cam: { ...cam0 }, hasLayout: true })
  moveCamera3d({ tx: 500 })
  net3d.cam.yaw = 1
  flush()
  expect(net3d.cam.yaw).toBe(1)
  expect(net3d.cam.tx).toBe(500)
})

test("a 3D layout's delayed fit does not reframe the next view", async () => {
  const flush = frames()
  vi.useFakeTimers({ toFake: ['setTimeout'] })
  cy.add([
    { group: 'nodes', data: { id: 'a' }, position: { x: 0, y: 0 } },
    { group: 'nodes', data: { id: 'b' }, position: { x: 900, y: 400 } },
  ])
  restore3d({ pos: {}, cam: { ...cam0 }, hasLayout: false })
  const run = runLayout3d('flat')
  await vi.advanceTimersByTimeAsync(30)
  await run
  restore3d({ pos: {}, cam: { ...cam0 }, hasLayout: true })
  await vi.advanceTimersByTimeAsync(600)
  flush()
  expect(net3d.cam).toEqual(cam0)
})

test('nodes of hidden groups move along with a 3D layout', async () => {
  const flush = frames()
  cy.add([
    { group: 'nodes', data: { id: 'a' }, position: { x: 1000, y: 1000 } },
    { group: 'nodes', data: { id: 'b' }, position: { x: 1100, y: 1000 } },
    { group: 'nodes', data: { id: 'c' }, position: { x: 1500, y: 1500 } },
  ])
  cy.getElementById('c').addClass('hidden-group')
  restore3d({ pos: {}, cam: { ...cam0 }, hasLayout: false })
  await runLayout3d('sphere')
  flush()
  const [a, b, c] = ['a', 'b', 'c'].map((id) => net3d.pos.get(id) as number[])
  // c keeps its place relative to the middle of the laid-out nodes
  expect(c[0] - (a[0] + b[0]) / 2).toBeCloseTo(450)
  expect(c[1] - (a[1] + b[1]) / 2).toBeCloseTo(500)
  expect(c[2] - (a[2] + b[2]) / 2).toBeCloseTo(0)
})
