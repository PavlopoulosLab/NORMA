import { afterEach, beforeAll, expect, test, vi } from 'vitest'
import { askApiReplace, init, normaApiLoad } from './wiring'
import { addNormaEntry, libSelection, normaLibrary } from '../layouts/controls'
import { init as initStringImporter } from '../string/wiring'

// Regression tests from the 2026-12 code review.

type Entry = { kind: string; name: string; parsed: { groups: { name: string }[] } }

beforeAll(() => {
  initStringImporter()
  init()
})

afterEach(() => {
  vi.restoreAllMocks()
})

function resetLibrary() {
  normaLibrary.network.length = 0
  normaLibrary.annotation.length = 0
  normaLibrary.colors.length = 0
  libSelection.networks.clear()
  libSelection.annotation = ''
  libSelection.colors = ''
}

const SESSION = { format: 'norma3-session', views: [] }

// The answer NORMA posts goes to window.parent (jsdom: the window itself)
// because a synthetic event has no source; the spy keeps it from looping.
function send(origin: string, requestId: number) {
  window.dispatchEvent(
    new MessageEvent('message', {
      data: { type: 'norma:load', payload: SESSION, requestId },
      origin,
    })
  )
}

function answers(spy: { mock: { calls: unknown[][] } }, requestId: number) {
  return spy.mock.calls
    .map((c) => c[0] as { type: string; ok: boolean; error?: string; requestId: number })
    .filter((m) => m.requestId === requestId)
}

const dialog = () => document.getElementById('apiLoadDialog') as HTMLDialogElement

test('a postMessage session into an empty page needs no question', async () => {
  resetLibrary()
  const spy = vi.spyOn(window, 'postMessage').mockImplementation(() => {})
  send('https://empty.example', 1)
  await vi.waitFor(() => expect(answers(spy, 1)).toHaveLength(1))
  expect(answers(spy, 1)[0]).toMatchObject({ type: 'norma:loaded', ok: true })
  expect(dialog().open).toBe(false)
})

test('a postMessage session that would replace work asks first, and Cancel keeps the work', async () => {
  resetLibrary()
  addNormaEntry('network', 'mine', 'Source\tTarget\nA\tB\n', '', null, {})
  const spy = vi.spyOn(window, 'postMessage').mockImplementation(() => {})
  send('https://other.example', 2)
  await vi.waitFor(() => expect(dialog().open).toBe(true))
  expect(document.getElementById('apiLoadOrigin')!.textContent).toBe('https://other.example')
  expect(answers(spy, 2)).toHaveLength(0)
  document.getElementById('btnApiLoadCancel')!.click()
  await vi.waitFor(() => expect(answers(spy, 2)).toHaveLength(1))
  expect(answers(spy, 2)[0]).toMatchObject({
    type: 'norma:loaded',
    ok: false,
    error: 'The user declined',
  })
  expect(dialog().open).toBe(false)
  expect((normaLibrary.network as Entry[]).map((e) => e.name)).toEqual(['mine'])
})

test('after a Cancel the same origin cannot reopen the question until reload', async () => {
  resetLibrary()
  addNormaEntry('network', 'mine', 'Source\tTarget\nA\tB\n', '', null, {})
  const spy = vi.spyOn(window, 'postMessage').mockImplementation(() => {})
  send('https://pushy.example', 5)
  // a second request while the first is still waiting gets no second dialog
  send('https://pushy.example', 6)
  await vi.waitFor(() => expect(dialog().open).toBe(true))
  await vi.waitFor(() => expect(answers(spy, 6)).toHaveLength(1))
  expect(answers(spy, 6)[0]).toMatchObject({ ok: false })
  document.getElementById('btnApiLoadCancel')!.click()
  await vi.waitFor(() => expect(answers(spy, 5)).toHaveLength(1))
  // declined from now on, without asking again
  send('https://pushy.example', 7)
  await vi.waitFor(() => expect(answers(spy, 7)).toHaveLength(1))
  expect(answers(spy, 7)[0]).toMatchObject({ ok: false })
  expect(dialog().open).toBe(false)
  expect((normaLibrary.network as Entry[]).map((e) => e.name)).toEqual(['mine'])
})

test('a double-encoded session is refused, not loaded without asking', async () => {
  resetLibrary()
  addNormaEntry('network', 'mine', 'Source\tTarget\nA\tB\n', '', null, {})
  const spy = vi.spyOn(window, 'postMessage').mockImplementation(() => {})
  window.dispatchEvent(
    new MessageEvent('message', {
      data: { type: 'norma:load', payload: JSON.stringify(JSON.stringify(SESSION)), requestId: 8 },
      origin: 'https://sneaky.example',
    })
  )
  await vi.waitFor(() => expect(answers(spy, 8)).toHaveLength(1))
  expect(answers(spy, 8)[0]).toMatchObject({
    ok: false,
    error: 'The payload must be a JSON object.',
  })
  expect(dialog().open).toBe(false)
  expect((normaLibrary.network as Entry[]).map((e) => e.name)).toEqual(['mine'])
})

test('Load replaces the work, and the origin is not asked again', async () => {
  resetLibrary()
  addNormaEntry('network', 'mine', 'Source\tTarget\nA\tB\n', '', null, {})
  const spy = vi.spyOn(window, 'postMessage').mockImplementation(() => {})
  send('https://trusted.example', 3)
  await vi.waitFor(() => expect(dialog().open).toBe(true))
  document.getElementById('btnApiLoadAccept')!.click()
  await vi.waitFor(() => expect(answers(spy, 3)).toHaveLength(1))
  expect(answers(spy, 3)[0]).toMatchObject({ ok: true })
  expect(normaLibrary.network).toHaveLength(0)

  addNormaEntry('network', 'again', 'Source\tTarget\nA\tB\n', '', null, {})
  send('https://trusted.example', 4)
  await vi.waitFor(() => expect(answers(spy, 4)).toHaveLength(1))
  expect(answers(spy, 4)[0]).toMatchObject({ ok: true })
  expect(dialog().open).toBe(false)
})

test('an API group named like a header word is kept, even when it is the first', async () => {
  resetLibrary()
  await normaApiLoad({
    name: 'hdr',
    edges: [{ source: 'TP53', target: 'MDM2' }],
    groups: [
      { name: 'Cluster', members: ['TP53'] },
      { name: 'Other', members: ['MDM2'] },
    ],
    annotations: [{ name: 'more', groups: { Pathway: ['MDM2'] } }],
  })
  const anns = normaLibrary.annotation as Entry[]
  expect(anns.map((e) => e.parsed.groups.map((g) => g.name))).toEqual([
    ['Cluster', 'Other'],
    ['Pathway'],
  ])
})

test('an API theme also sets the theme selector, and an unknown one falls back to White', async () => {
  resetLibrary()
  const sel = document.getElementById('themeSelect') as HTMLSelectElement
  await normaApiLoad({
    name: 't1',
    edges: [{ source: 'A', target: 'B' }],
    settings: { theme: 'Dark' },
  })
  expect(sel.value).toBe('dark')
  await normaApiLoad({
    name: 't2',
    edges: [{ source: 'A', target: 'B' }],
    settings: { theme: 'nope' },
  })
  expect(sel.value).toBe('white')
})

test('an approved origin is not turned away while another page waits for an answer', async () => {
  resetLibrary()
  addNormaEntry('network', 'mine', 'Source\tTarget\nA\tB\n', '', null, {})
  const spy = vi.spyOn(window, 'postMessage').mockImplementation(() => {})
  // approve partner.example first
  send('https://partner.example', 20)
  await vi.waitFor(() => expect(dialog().open).toBe(true))
  document.getElementById('btnApiLoadAccept')!.click()
  await vi.waitFor(() => expect(answers(spy, 20)).toHaveLength(1))
  // another page's question is now open and unanswered
  addNormaEntry('network', 'again', 'Source\tTarget\nA\tB\n', '', null, {})
  send('https://waiting.example', 21)
  await vi.waitFor(() => expect(dialog().open).toBe(true))
  send('https://partner.example', 22)
  send('https://partner.example', 23)
  await vi.waitFor(() => expect(answers(spy, 23)).toHaveLength(1))
  expect(answers(spy, 22)[0]).toMatchObject({ ok: true })
  expect(answers(spy, 23)[0]).toMatchObject({ ok: true })
  document.getElementById('btnApiLoadCancel')!.click()
  await vi.waitFor(() => expect(answers(spy, 21)).toHaveLength(1))
})

test('pages without an address are told apart by their window', async () => {
  const fileA = {} as Window
  const fileB = {} as Window
  // file A asks and is declined
  const a = askApiReplace('null', fileA)
  await vi.waitFor(() => expect(dialog().open).toBe(true))
  document.getElementById('btnApiLoadCancel')!.click()
  expect(await a).toBe(false)
  // A is now declined without a dialog, but B (another local file) is still asked
  expect(await askApiReplace('null', fileA)).toBe(false)
  const b = askApiReplace('null', fileB)
  await vi.waitFor(() => expect(dialog().open).toBe(true))
  document.getElementById('btnApiLoadAccept')!.click()
  expect(await b).toBe(true)
  expect(await askApiReplace('null', fileB)).toBe(true)
})
