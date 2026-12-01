import { expect, test, vi } from 'vitest'

const runStringImport = vi.hoisted(() => vi.fn())
vi.mock('./import', () => ({ runStringImport }))
vi.mock('./groupings', () => ({ runStringGroupings: () => {} }))
vi.mock('./ui_state', () => ({ updateStringUI: () => {} }))

test('Ctrl+Enter does not start a second STRING import while one is running', async () => {
  const { init } = await import('./wiring')
  const { stringState } = await import('./requests')
  init()
  const query = document.getElementById('stringQuery') as HTMLTextAreaElement
  const ctrlEnter = () =>
    query.dispatchEvent(
      new KeyboardEvent('keydown', { key: 'Enter', ctrlKey: true, bubbles: true })
    )

  stringState.busy = true
  ctrlEnter()
  expect(runStringImport).not.toHaveBeenCalled()

  stringState.busy = false
  ctrlEnter()
  expect(runStringImport).toHaveBeenCalledTimes(1)
})
