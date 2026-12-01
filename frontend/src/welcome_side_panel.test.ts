import { beforeAll, expect, test, vi } from 'vitest'

// The empty-canvas shortcuts jump to a sidebar tab, so a collapsed side panel
// (the default on phones) must open first.
const calls = vi.hoisted(() => [] as string[])

vi.mock('./cy', () => ({ cy: { on: () => {}, nodes: () => ({ length: 0 }) } }))
vi.mock('./side_panel', () => ({ expandSidePanel: () => calls.push('expand') }))
vi.mock('./side_tabs', () => ({ switchSideTab: (t: string) => calls.push('tab:' + t) }))
vi.mock('./wiring', () => ({ switchTab: () => {} }))

beforeAll(async () => {
  const { init } = await import('./welcome')
  init()
})

test.each([
  ['btnEmpty2Db', 'db'],
  ['btnEmpty2Upload', 'data'],
])('%s opens the side panel before switching to the %s tab', (id, tab) => {
  calls.length = 0
  document.getElementById(id)!.click()
  expect(calls).toEqual(['expand', 'tab:' + tab])
})
