import { expect, test, vi } from 'vitest'

const views = vi.hoisted(() => {
  const a = { name: 'A', autoName: true }
  const b = { name: 'Example', autoName: true }
  return { a, b, active: a }
})

vi.mock('./profiler', () => ({
  activeView: () => views.active,
  createView: () => {},
  renderViewBar: () => {},
  switchView: () => {},
  uniqueViewName: (n: string) => n,
}))

test('an open rename box renames the view it was opened for', async () => {
  const { init } = await import('./viewbar')
  init()
  document.getElementById('btnViewRename')!.click()
  const input = document.getElementById('viewNameInput') as HTMLInputElement
  input.value = 'Renamed'

  views.active = views.b // e.g. an example opens in a new view meanwhile
  input.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }))

  expect(views.a.name).toBe('Renamed')
  expect(views.b.name).toBe('Example')
})
