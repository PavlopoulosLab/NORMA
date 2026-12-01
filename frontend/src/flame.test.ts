import { afterEach, expect, test, vi } from 'vitest'
import { flameLists, flameRelayBody } from './flame'
import { openInArena3d } from './contours'
import { cy } from './cy'
import { openBlankTab, webUrl } from './string/requests'

// Regression tests from the 2026-12 code review: what NORMA sends to Flame and
// what it loads from the Arena3D and Flame answers.

afterEach(() => {
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
})

test('lists named "organism" or "__proto__" reach the Flame relay as lists', () => {
  cy.elements().remove()
  cy.add([
    { data: { id: 'TP53', groups: ['organism'] } },
    { data: { id: 'MDM2', groups: ['__proto__'] } },
    { data: { id: 'ATM', groups: ['organism', 'other'] } },
  ])
  const { lists } = flameLists('groups')
  const names = lists.map((l: { name: string }) => l.name)
  expect(names).not.toContain('organism')
  expect(names).toContain('__proto__')
  const body = JSON.parse(JSON.stringify(flameRelayBody(lists, 9606))) as Record<string, unknown>
  expect(body.organism).toBe(9606)
  expect(Object.keys(body)).toHaveLength(lists.length + 1)
  expect(body['__proto__']).toEqual(['MDM2'])
  expect(body['organism (list)']).toEqual(['TP53', 'ATM'])
  cy.elements().remove()
})

test('only http and https answers are web links', () => {
  expect(webUrl('https://arena3d.org/?token=1')).toBe('https://arena3d.org/?token=1')
  expect(webUrl('http://flame-enrich.org/x')).toBe('http://flame-enrich.org/x')
  expect(webUrl('javascript:alert(1)')).toBeNull()
  expect(webUrl(' JavaScript:alert(1)')).toBeNull()
  expect(webUrl('data:text/html,<script>alert(1)</script>')).toBeNull()
  expect(webUrl('/relative')).toBeNull()
  expect(webUrl(undefined)).toBeNull()
})

function fakeTab() {
  return {
    opener: window as unknown,
    closed: false,
    close: vi.fn(),
    location: { href: '' },
    document: { write: vi.fn() },
  }
}

test('the blank tab is cut off from NORMA before it is used', () => {
  const tab = fakeTab()
  vi.spyOn(window, 'open').mockReturnValue(tab as unknown as Window)
  expect(openBlankTab('<p>wait</p>')).toBe(tab)
  expect(tab.opener).toBeNull()
  expect(tab.document.write).toHaveBeenCalledWith('<p>wait</p>')
})

test('a javascript: link from Arena3D is not loaded into the tab', async () => {
  cy.elements().remove()
  cy.add([
    { data: { id: 'A' } },
    { data: { id: 'B' } },
    { data: { id: 'e', source: 'A', target: 'B' } },
  ])
  const tab = fakeTab()
  vi.spyOn(window, 'open').mockReturnValue(tab as unknown as Window)
  ;(document.getElementById('arenaAddress') as HTMLInputElement).value = 'https://arena3d.test'
  vi.stubGlobal(
    'fetch',
    vi.fn(async (url: string) =>
      String(url).includes('ping')
        ? new Response('{}', { status: 200 })
        : new Response(JSON.stringify({ url: 'javascript:alert(document.domain)' }), {
            status: 200,
          })
    )
  )
  await openInArena3d('view')
  expect(tab.location.href).toBe('')
  expect(tab.close).toHaveBeenCalled()
  expect(window.open).toHaveBeenCalledTimes(1)
  expect(document.getElementById('arenaStatus')!.textContent).toContain('not a web address')
  cy.elements().remove()
})
