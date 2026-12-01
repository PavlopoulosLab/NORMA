import { expect, test, vi } from 'vitest'

const handlers = vi.hoisted(() => ({}) as Record<string, () => void>)

vi.mock('./state', () => ({ S: {} }))
vi.mock('./cy', () => ({
  cy: {
    on(events: string, fn: () => void) {
      for (const e of events.split(' ')) handlers[e] = fn
    },
    nodes: () => ({ length: 3 }),
    edges: () => ({ length: 2 }),
  },
}))
vi.mock('./wiring', () => ({ switchTab: () => {} }))
vi.mock('./side_tabs', () => ({ switchSideTab: () => {} }))
vi.mock('./network_state', () => ({ getUsedGroups: () => [], UNGROUPED: '' }))
vi.mock('./layouts/controls', () => ({ setLayoutMode: () => {} }))
vi.mock('./layouts/run', () => ({ runGroupLayout: () => {} }))

test("'Don't show this again' holds when the card is dismissed by a canvas tap", async () => {
  localStorage.clear()
  const { init, offerNextSteps } = await import('./next_steps')
  init()
  offerNextSteps()
  const card = document.getElementById('nextSteps') as HTMLElement
  expect(card.hidden).toBe(false)

  const off = document.getElementById('nextStepsOff') as HTMLInputElement
  off.checked = true
  off.dispatchEvent(new Event('change', { bubbles: true }))
  handlers.tap()
  expect(card.hidden).toBe(true)

  offerNextSteps()
  expect(card.hidden).toBe(true)
})
