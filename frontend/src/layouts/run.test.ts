import { afterEach, expect, test, vi } from 'vitest'
import { cy } from '../cy'
import { S } from '../state'
import { activeView, captureActiveView, clearCanvas, views } from '../profiler'
import { abortLayouts, runGroupLayout, runLayout } from './run'
import { setStatus } from './controls'

// the STRING panel this refreshes is built at start-up, which tests skip
vi.mock('../recording', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../recording')>()),
  updateContextInfo: () => {},
}))

const button = () => document.getElementById('btnRunLayout') as HTMLButtonElement
const status = () => document.getElementById('layoutStatus') as HTMLElement

// a computed (FR) layout that is under way: the button is off, the busy note is up
function startLayout() {
  cy.elements().remove()
  cy.add(['a', 'b', 'c', 'd'].map((id) => ({ group: 'nodes' as const, data: { id } })))
  cy.add([
    { group: 'edges', data: { id: 'ab', source: 'a', target: 'b' } },
    { group: 'edges', data: { id: 'bc', source: 'b', target: 'c' } },
    { group: 'edges', data: { id: 'cd', source: 'c', target: 'd' } },
  ])
  runLayout('fr')
  expect(button().disabled).toBe(true)
  expect(status().textContent).toContain('Computing layout')
}

const settle = () => new Promise((r) => setTimeout(r, 30))

afterEach(() => {
  views.length = 0
  S.activeViewId = null
  cy.elements().remove()
})

test('clearing the canvas mid-layout re-enables Run layout and clears the busy note', async () => {
  startLayout()
  clearCanvas()
  await settle()
  expect(button().disabled).toBe(false)
  expect(status().textContent).toBe('')
})

test('capturing the view (view switch, Save session) mid-layout leaves Run layout usable', async () => {
  views.push({ id: 'v1', name: 'View 1' } as never)
  S.activeViewId = 'v1' as never
  expect(activeView()).not.toBeNull()
  startLayout()
  captureActiveView()
  await settle()
  expect(button().disabled).toBe(false)
  expect(status().textContent).toBe('')
})

const wait = (ms: number) => new Promise((r) => setTimeout(r, ms))

test('saving a session mid-layout lets the layout finish instead of freezing it', async () => {
  views.push({ id: 'v1', name: 'View 1' } as never)
  S.activeViewId = 'v1' as never
  startLayout()
  const seq = S.layoutRunSeq
  captureActiveView({ leaving: false }) // what Save session does
  expect(S.layoutRunSeq).toBe(seq) // not cancelled
  for (let i = 0; i < 100 && button().disabled; i++) await wait(20)
  expect(button().disabled).toBe(false)
  expect(status().textContent).not.toContain('Computing layout')
})

function smallGraph() {
  cy.elements().remove()
  const ids = Array.from({ length: 12 }, (_, i) => `n${i}`)
  cy.add(
    ids.map((id, i) => ({
      group: 'nodes' as const,
      data: { id },
      position: { x: i * 7, y: (i % 3) * 5 },
    }))
  )
  cy.add(
    ids.slice(1).map((id, i) => ({
      group: 'edges' as const,
      data: { id: `e${i}`, source: ids[i], target: id },
    }))
  )
}

const snapshot = () => JSON.stringify(cy.nodes().map((n) => n.position()))

// Starts an animated cose and reports whether it has finished. The tests
// below interrupt it mid-way, so they check it is still running then:
// otherwise they would pass without testing anything.
function startCose() {
  let finished = false
  const onStop = (e: { layout?: { options?: { name?: string } } }) => {
    if (e.layout && e.layout.options && e.layout.options.name === 'cose') finished = true
  }
  cy.on('layoutstop', onStop as never)
  runLayout('cose')
  return {
    running: () => !finished,
    done: () => cy.off('layoutstop', onStop as never),
  }
}

test('restoring positions mid-way through an animated cose layout keeps them (undo)', async () => {
  smallGraph()
  const cose = startCose()
  await wait(50)
  expect(cose.running(), 'cose finished before the test could interrupt it').toBe(true)
  abortLayouts()
  cose.done()
  cy.nodes().positions(() => ({ x: 1, y: 2 }))
  const restored = snapshot()
  await wait(600)
  expect(snapshot()).toBe(restored)
})

test('a new layout stops an animated one still running', async () => {
  smallGraph()
  const cose = startCose()
  await wait(50)
  expect(cose.running(), 'cose finished before the test could interrupt it').toBe(true)
  runLayout('grid')
  cose.done()
  await wait(1500) // both would be over by now
  const after = snapshot()
  // where the grid layout puts the nodes, whatever their positions were
  cy.nodes().layout({ name: 'grid', animate: false }).run()
  expect(after).toBe(snapshot())
})

test('a group layout with no active groups explains its fallback after it finishes', async () => {
  // "Separate overlapping nodes after each layout" (on by default) writes its
  // own note when it moves nodes; the fallback explanation must stay above it
  const box = document.getElementById('autoSeparate') as HTMLInputElement
  const wasChecked = box.checked
  box.checked = true
  // set at start-up by deoverlap.ts; not part of the typed state
  type Note = { level: string; text: string }
  const st = S as typeof S & { autoSeparate?: (notes?: Note[]) => void }
  const before = st.autoSeparate
  st.autoSeparate = (notes: Note[] = []) =>
    setStatus('layoutStatus', [
      ...notes,
      { level: 'ok', text: 'Moved 3 overlapping nodes apart after the layout.' },
    ])
  try {
    startLayout()
    runGroupLayout()
    for (let i = 0; i < 100 && button().disabled; i++) await wait(20)
    await wait(20)
    expect(button().disabled).toBe(false)
    expect(status().textContent).toContain('no active groups')
    expect(status().textContent).toContain('Moved 3 overlapping nodes apart')
  } finally {
    st.autoSeparate = before
    box.checked = wasChecked
  }
})

test('the animation that ends a computed layout is stopped by an abort (undo, view restore)', async () => {
  cy.elements().remove()
  const ids = Array.from({ length: 12 }, (_, i) => `n${i}`)
  cy.add(ids.map((id) => ({ group: 'nodes' as const, data: { id }, position: { x: 0, y: 0 } })))
  cy.add(
    ids.slice(1).map((id, i) => ({
      group: 'edges' as const,
      data: { id: `e${i}`, source: ids[i], target: id },
    }))
  )
  const at = () =>
    cy.nodes().map((n) => `${n.position('x').toFixed(3)},${n.position('y').toFixed(3)}`)
  const start = at().join(' ')
  const started = new Promise((r) => cy.one('layoutstart', r))
  runLayout('fr')
  // the final 500 ms animation: Cytoscape briefly places the nodes at their
  // targets when it starts (to fit the view), so look a little later
  await started
  await wait(120)
  expect(at().join(' ')).not.toBe(start)
  abortLayouts()
  const stopped = at().join(' ')
  await wait(700)
  expect(at().join(' ')).toBe(stopped)
})
