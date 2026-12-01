import { expect, test, vi } from 'vitest'
import { cy } from './cy'
import { S } from './state'

// the STRING panel this refreshes is built at start-up, which tests skip
vi.mock('./recording', async (importOriginal) => {
  const real = await importOriginal<typeof import('./recording')>()
  return { ...real, updateContextInfo: () => {} }
})

const { init: initDownloads } = await import('./demo_downloads')
const { init: initRecording } = await import('./recording')

test('a layout that reports layoutstop twice is counted as stopped once', () => {
  initDownloads()
  initRecording()
  const first = { name: 'first' },
    second = { name: 'second' }
  cy.emit({ type: 'layoutstart', layout: first } as never)
  // a stopped animated cose: its stop() and its last queued frame both fire layoutstop
  cy.emit({ type: 'layoutstop', layout: first } as never)
  cy.emit({ type: 'layoutstart', layout: second } as never)
  cy.emit({ type: 'layoutstop', layout: first } as never)
  // the second layout is still running
  expect(S.cyLayoutsRunning).toBe(1)
  cy.emit({ type: 'layoutstop', layout: second } as never)
  expect(S.cyLayoutsRunning).toBe(0)
})
