import { afterEach, expect, test, vi } from 'vitest'
import { cy } from '../cy'
import { S } from '../state'
import { activeView, captureActiveView, clearCanvas, views } from '../profiler'
import { runLayout } from './run'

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
