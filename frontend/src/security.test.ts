import { expect, test } from 'vitest'
import { cleanLegendExtra } from './hulls'
import { restoredStatus, statusNotes } from './profiler'
import { setStatus } from './layouts/controls'

// Regression tests from the 2026-12 code review: session data and links must
// not be able to put markup into the page.

test('legendExtra colors that are not plain CSS colors are replaced', () => {
  const out = cleanLegendExtra([
    {
      title: 't',
      items: [
        { label: 'x', color: '"/><img src=x onerror=alert(1)>' },
        { label: 'ok', color: '#12ab34' },
      ],
    },
    { title: 'broken' },
    null,
  ])
  expect(out).toHaveLength(1)
  expect(out[0].items[0].color).toBe('#888888')
  expect(out[0].items[1].color).toBe('#12ab34')
  expect(out[0].items[0].kind).toBe('glyph')
})

test('saved status notes are restored as text, never as markup', () => {
  document.body.innerHTML = '<div id="normaStatus"></div>'
  setStatus(
    'normaStatus',
    restoredStatus([{ level: 'error', text: '<img src=x onerror=alert(1)>' }])
  )
  const el = document.getElementById('normaStatus')!
  expect(el.querySelector('img')).toBeNull()
  expect(el.textContent).toContain('<img src=x onerror=alert(1)>')
})

test('old sessions that saved status markup keep only its text', () => {
  const notes = restoredStatus(
    '<div class="note warn">Careful <b>here</b><button>Undo</button></div><img src=x onerror=alert(1)>'
  )
  expect(notes).toEqual([{ level: 'warn', text: 'Careful here' }])
  expect(restoredStatus(undefined)).toEqual([])
  expect(restoredStatus([{ level: 'evil', text: 'x' }, 5, { text: '' }])).toEqual([
    { level: 'ok', text: 'x' },
  ])
})

test('statusNotes skips busy notes and button labels', () => {
  document.body.innerHTML =
    '<div id="s"><div class="note ok">Loaded<button>Open</button></div><div class="note busy">Working</div></div>'
  expect(statusNotes(document.getElementById('s'))).toEqual([{ level: 'ok', text: 'Loaded' }])
})
