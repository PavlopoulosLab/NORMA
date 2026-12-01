import { afterEach, beforeAll, expect, test, vi } from 'vitest'
import { cy } from './cy'
import { S } from './state'
import { EDGE_TYPES } from './palette'
import { NORMA_CFG } from './config'
import { normaLibrary } from './layouts/controls'
import * as layoutInput from './layouts/input'
import {
  dbCancel,
  filterGoModels,
  goState,
  goAnnotateView,
  goLoadModels,
  groupAnalysisState,
  init,
  loadSession,
  omnipathFetch,
  reactomeFetch,
  refreshEnrichmentChoices,
  shortestPathPlan,
  xmlEsc,
} from './enrichment'

// the layout the runtime table times can be made to fail; it runs as usual otherwise
vi.mock('./layouts/input', async (importOriginal) => {
  const mod = await importOriginal<typeof import('./layouts/input')>()
  return { ...mod, strategyVirtualNodes: vi.fn(mod.strategyVirtualNodes) }
})

const el = <T extends HTMLElement = HTMLInputElement>(id: string) =>
  document.getElementById(id) as unknown as T

const json = (body: unknown) =>
  new Response(JSON.stringify(body), {
    status: 200,
    headers: { 'Content-Type': 'application/json' },
  })

beforeAll(() => {
  init()
  // database requests go straight to the services: no relay ping, so no test
  // depends on what an earlier test's fetch stub answered
  NORMA_CFG.features.relays.databases = false
})

afterEach(() => {
  vi.unstubAllGlobals()
  cy.elements().remove()
})

// the URL a request was sent to, whether direct or through the relay
const sentUrl = (input: unknown) => {
  const u = String(input)
  const m = u.match(/[?&]url=([^&]+)/)
  return m ? decodeURIComponent(m[1]) : u
}

test('a session cannot pollute Object.prototype through edgeTypes', () => {
  // JSON.parse keeps "__proto__" as an own key, as a session file, link or message would
  const session = JSON.parse(
    '{"format":"norma3-session","views":[],"edgeTypes":{' +
      '"__proto__":{"color":"#ffffff","label":"X"},' +
      '"constructor":{"color":"#ffffff","label":"Y"}}}'
  )
  const proto = Object.prototype as Record<string, unknown>
  const ctor = Object as unknown as Record<string, unknown>
  try {
    loadSession(session)
  } catch {
    // the views part needs the whole page wired up; edge types are read before it
  }
  try {
    const plain: Record<string, unknown> = {}
    expect(plain.label).toBeUndefined()
    expect(plain.color).toBeUndefined()
    expect(ctor.label).toBeUndefined()
    expect(Object.hasOwn(EDGE_TYPES, '__proto__')).toBe(false)
  } finally {
    delete proto.label
    delete proto.color
    delete ctor.label
    delete ctor.color
  }
})

test('shortest paths keep the edges walked against their data direction when shown undirected', () => {
  el<HTMLSelectElement>('edgeDirection').value = 'undirected'
  S.activeTypes.add('link')
  cy.add([
    { data: { id: 'A' } },
    { data: { id: 'B' } },
    { data: { id: 'C' } },
    { data: { id: 'e1', source: 'A', target: 'B', type: 'link', directed: true } },
    { data: { id: 'e2', source: 'C', target: 'B', type: 'link', directed: true } },
  ])
  const plan = shortestPathPlan('A', 'C')!
  expect(plan.d).toBe(2)
  expect(plan.keep.sort()).toEqual(['A', 'B', 'C'])
  // snapshot edges carry the data's directed flag
  const e1 = { id: 'e1', source: 'A', target: 'B', directed: true }
  const e2 = { id: 'e2', source: 'C', target: 'B', directed: true }
  expect(plan.onPath(e1)).toBe(true)
  expect(plan.onPath(e2)).toBe(true)
})

test('shortest paths drop edges against their direction when all edges are shown directed', () => {
  el<HTMLSelectElement>('edgeDirection').value = 'directed'
  S.activeTypes.add('link')
  // A->B->C, plus a C-B edge that is undirected in the data but shown as C->B
  cy.add([
    { data: { id: 'A' } },
    { data: { id: 'B' } },
    { data: { id: 'C' } },
    { data: { id: 'e1', source: 'A', target: 'B', type: 'link', directed: true } },
    { data: { id: 'e2', source: 'B', target: 'C', type: 'link', directed: true } },
    { data: { id: 'e3', source: 'C', target: 'B', type: 'link' } },
  ])
  const plan = shortestPathPlan('A', 'C')!
  expect(plan.d).toBe(2)
  expect(plan.onPath({ id: 'e1', source: 'A', target: 'B', directed: true })).toBe(true)
  expect(plan.onPath({ id: 'e2', source: 'B', target: 'C', directed: true })).toBe(true)
  // the search never walked C->B backwards, so that edge is not on a path
  expect(plan.onPath({ id: 'e3', source: 'C', target: 'B' })).toBe(false)
  el<HTMLSelectElement>('edgeDirection').value = 'undirected'
})

async function omnipathUrlFor(organism: string, query: string) {
  const urls: string[] = []
  vi.stubGlobal(
    'fetch',
    vi.fn(async (input: unknown) => {
      urls.push(sentUrl(input))
      return json([])
    })
  )
  el<HTMLSelectElement>('omnipathOrganism').value = organism
  el('omnipathQuery').value = query
  await omnipathFetch()
  const url = urls.find((u) => u.includes('/interactions?'))!
  return new URL(url).searchParams.get('partners')!.split(',')
}

test('OmniPath sends human queries in uppercase', async () => {
  expect(await omnipathUrlFor('9606', 'egfr, p00533')).toEqual(['EGFR', 'P00533'])
})

test('OmniPath keeps mouse and rat symbols in their own case', async () => {
  // OmniPath stores mouse and rat symbols capitalized (Egfr) and matches case-sensitively
  expect(await omnipathUrlFor('10090', 'Egfr, Ctnnb1')).toEqual(['Egfr', 'Ctnnb1'])
  const rat = await omnipathUrlFor('10116', 'EGFR')
  expect(rat).toContain('Egfr')
  expect(rat).not.toEqual(['EGFR'])
  // UniProt accessions are uppercase whatever the organism
  expect(await omnipathUrlFor('10090', 'p01133')).toContain('P01133')
  // symbols that look like accessions once uppercased keep their own form too
  const p2 = await omnipathUrlFor('10090', 'P2ry12')
  expect(p2).toContain('P2ry12')
  expect(p2).toContain('P2RY12')
  expect(await omnipathUrlFor('10090', 'p2ry12')).toContain('P2ry12')
})

test('QuickGO annotations report the page cap and failed batches instead of dropping them', async () => {
  // 150 proteins: two batches; the first has more than 25 pages, the second fails on page 2
  const accs = Array.from({ length: 150 }, (_, i) => `P${String(10000 + i).padStart(5, '0')}`)
  cy.add(accs.map((id) => ({ data: { id } })))
  el<HTMLSelectElement>('goMinSize').value = '500'
  document
    .querySelectorAll<HTMLInputElement>('#goAspects input')
    .forEach((i) => (i.checked = i.value === 'biological_process'))
  let pagesRead = 0
  vi.stubGlobal(
    'fetch',
    vi.fn(async (input: unknown) => {
      const url = new URL(sentUrl(input))
      const ids = url.searchParams.get('geneProductId')!.split(',')
      const page = +url.searchParams.get('page')!
      if (ids[0] === accs[100] && page === 2) return new Response('upstream down', { status: 503 })
      pagesRead++
      return json({
        results: [{ geneProductId: `UniProtKB:${ids[0]}`, goId: 'GO:1', goName: `term ${page}` }],
        pageInfo: { total: ids[0] === accs[0] ? 29 : 3, current: page },
      })
    })
  )
  await goAnnotateView()
  const status = el('goStatus').textContent || ''
  expect(pagesRead).toBe(26)
  expect(status).toMatch(/1 of 2 batches .*more than 25 pages/)
  expect(status).toMatch(/1 of 2 batches .*could not be read in full/)
  expect(status).toMatch(/503/)
})

test('GO-CAM model filter survives the title lookup and names newly shown models', async () => {
  const ids = Array.from({ length: 100 }, (_, i) => `m${String(i).padStart(3, '0')}`)
  let release: () => void = () => {}
  const gate = new Promise<void>((r) => (release = r))
  const titled: string[] = []
  vi.stubGlobal(
    'fetch',
    vi.fn(async (input: unknown) => {
      const url = sentUrl(input)
      if (url.includes('/models')) return json(ids.map((id) => ({ gocam: `http://x/${id}` })))
      const id = url.split('/').pop()!
      await gate
      titled.push(id)
      return json({ id, title: id === 'm005' ? 'Insulin signalling' : `Title ${id}` })
    })
  )
  el('goModelFilter').value = ''
  const loading = goLoadModels()
  // typed while the titles of the first 60 models load
  await vi.waitFor(() => expect(el('goStatus').textContent).toMatch(/Reading model titles/))
  el('goModelFilter').value = 'insulin'
  filterGoModels()
  release()
  await loading
  const options = () => [...el<HTMLSelectElement>('goModel').options].map((o) => o.text)
  expect(options()).toEqual(['Insulin signalling (m005)'])

  // a filter showing models beyond the first 60 looks their titles up
  el('goModelFilter').value = 'm08'
  filterGoModels()
  await vi.waitFor(() => expect(options()).toContain('Title m085 (m085)'), { timeout: 3000 })
  expect(titled.filter((id) => id === 'm005')).toHaveLength(1)
})

test('the background GO-CAM title lookup keeps the status, the chosen model and the buttons', async () => {
  const ids = Array.from({ length: 100 }, (_, i) => `g${String(i).padStart(3, '0')}`)
  let release: () => void = () => {}
  let gate: Promise<void> = Promise.resolve()
  vi.stubGlobal(
    'fetch',
    vi.fn(async (input: unknown) => {
      const url = sentUrl(input)
      if (url.includes('/models')) return json(ids.map((id) => ({ gocam: `http://x/${id}` })))
      const id = url.split('/').pop()!
      await gate
      return json({ id, title: `Title ${id}` })
    })
  )
  el('goModelFilter').value = ''
  await goLoadModels()
  // a later result in the status (e.g. from Add GO groupings) and a chosen model
  el('goStatus').innerHTML = '<div class="note ok">Added 12 GO groupings.</div>'
  gate = new Promise<void>((r) => (release = r))
  el('goModelFilter').value = 'g09'
  filterGoModels()
  const sel = el<HTMLSelectElement>('goModel')
  sel.value = 'g095'
  // while the titles load, the GO buttons stay usable and the status stays
  await new Promise((r) => setTimeout(r, 700))
  const goButtons = [...document.querySelectorAll<HTMLButtonElement>('[data-db-run="go"]')]
  expect(goButtons.length).toBeGreaterThan(0)
  expect(goButtons.every((b) => !b.disabled)).toBe(true)
  expect(el('goStatus').textContent).toContain('Added 12 GO groupings.')
  release()
  await vi.waitFor(
    () => expect([...sel.options].map((o) => o.text)).toContain('Title g095 (g095)'),
    { timeout: 3000 }
  )
  expect(sel.value).toBe('g095')
  expect(el('goStatus').textContent).toContain('Added 12 GO groupings.')
})

test('a relay the ping announced but that answers without NORMA is bypassed', async () => {
  NORMA_CFG.features.relays.databases = true
  const sent: string[] = []
  vi.stubGlobal(
    'fetch',
    vi.fn(async (input: unknown) => {
      const u = String(input)
      sent.push(u)
      if (u.includes('string-api/ping'))
        return json({ norma_proxy: true, relays: { string: false, databases: true } })
      // a reverse proxy that forwards the ping but not db-api/: no X-Norma-Relay
      if (u.startsWith('db-api/')) return new Response('Not found', { status: 404 })
      return json([])
    })
  )
  try {
    el<HTMLSelectElement>('omnipathOrganism').value = '9606'
    el('omnipathQuery').value = 'EGFR'
    await omnipathFetch()
    expect(sent.some((u) => u.startsWith('db-api/'))).toBe(true)
    // the same request went out directly, and later ones skip the relay
    expect(sent.some((u) => /^https:\/\/[^/]*omnipath/.test(u))).toBe(true)
    expect(el('omnipathStatus').textContent).not.toMatch(/no database relay/)
  } finally {
    NORMA_CFG.features.relays.databases = false
  }
})

test("enrichment leaves out each group's own term when the view shows the term annotation", () => {
  // the view's groups X and Y come from annotation "ann-own" (X labelled "Group X")
  const groups = { X: ['a', 'b', 'c', 'd', 'e'], Y: ['f', 'g', 'h', 'i', 'j'] }
  const lib = normaLibrary as unknown as Record<string, unknown[]>
  lib.annotation.push({
    id: 'ann-own',
    name: 'own.tsv',
    parsed: { groups: Object.entries(groups).map(([name, members]) => ({ name, members })) },
  })
  S.groupAttrs.X = { label: 'Group X' }
  ;(S as { currentLibView: unknown }).currentLibView = { nets: 'n', annotation: 'ann-own' }
  cy.add(
    Object.entries(groups).flatMap(([g, ids]) => ids.map((id) => ({ data: { id, groups: [g] } })))
  )
  try {
    el<HTMLSelectElement>('gaSets').value = 'groups'
    el<HTMLSelectElement>('gaBackground').value = 'view'
    refreshEnrichmentChoices()
    const run = (setsFrom: string, terms: string) => {
      el<HTMLSelectElement>('gaSetsFrom').value = setsFrom
      el<HTMLSelectElement>('gaTerms').value = terms
      expect(el<HTMLSelectElement>('gaSetsFrom').value).toBe(setsFrom)
      expect(el<HTMLSelectElement>('gaTerms').value).toBe(terms)
      el('btnGaEnrich').click()
      return (groupAnalysisState.enrichment as unknown as { rows: unknown[] }).rows
    }
    expect(run('view', 'ann-own')).toEqual([])
    expect(run('ann-own', 'view')).toEqual([])
  } finally {
    lib.annotation.splice(
      lib.annotation.findIndex((e) => (e as { id: string }).id === 'ann-own'),
      1
    )
    delete S.groupAttrs.X
    S.currentLibView = null
    groupAnalysisState.enrichment = null
  }
})

test('a failing step of the runtime table ends the run and keeps the timed rows', async () => {
  const layout = vi.mocked(layoutInput.strategyVirtualNodes)
  // a warm-up and a timed run for 100 nodes, then the warm-up for 500 nodes fails
  let calls = 0
  layout.mockImplementation(async (...args) => {
    if (++calls === 3) throw new Error('A layout is already running')
    return (
      await vi.importActual<typeof import('./layouts/input')>('./layouts/input')
    ).strategyVirtualNodes(...args)
  })
  try {
    el<HTMLInputElement>('runtimeGrid').checked = false
    el<HTMLSelectElement>('runtimeMax').value = '1000'
    el('btnRuntime').click()
    await vi.waitFor(() => expect(el('btnRuntime').textContent).toBe('Time the main steps'), {
      timeout: 15000,
    })
    const status = el('runtimeStatus')
    expect(status.querySelector('.busy')).toBeNull()
    expect(status.textContent).toMatch(/A layout is already running/)
    expect(el<HTMLButtonElement>('btnRuntimeTsv').disabled).toBe(false)
  } finally {
    layout.mockReset()
  }
}, 20000)

test('cancelling an import aborts every request it has running', async () => {
  const signals: AbortSignal[] = []
  const pathways = [1, 2, 3, 4].map((i) => ({ dbId: i, stId: `P${i}`, schemaClass: 'Pathway' }))
  vi.stubGlobal(
    'fetch',
    vi.fn(async (input: unknown, init?: RequestInit) => {
      const url = sentUrl(input)
      if (url.includes('/data/query/')) return json({ hasEvent: [1, 2, 3, 4] })
      if (url.includes('/R-TOP/containedEvents'))
        return json([...pathways, { dbId: 9, stId: 'R9', schemaClass: 'Reaction' }])
      // sub-pathways: answer only when aborted
      const signal = init!.signal!
      signals.push(signal)
      return new Promise<Response>((_, reject) =>
        signal.addEventListener('abort', () =>
          reject(new DOMException('The operation was aborted.', 'AbortError'))
        )
      )
    })
  )
  const pick = el<HTMLSelectElement>('reactomePathway')
  pick.add(new Option('Top pathway', 'R-TOP'))
  pick.value = 'R-TOP'
  const running = reactomeFetch()
  await vi.waitFor(() => expect(signals).toHaveLength(4))
  dbCancel('reactome')
  await running
  expect(signals.every((s) => s.aborted)).toBe(true)
  expect(el('reactomeStatus').textContent).toMatch(/Cancelled/)
  pick.innerHTML = ''
})

test('GraphML and GEXF text drops characters XML forbids, so the file still parses', () => {
  const id = 'TP53\u000Bx\u0001\uFFFE&<"'
  const xml = `<graph><node id="${xmlEsc(id)}">${xmlEsc(id)}</node></graph>`
  const doc = new DOMParser().parseFromString(xml, 'application/xml')
  expect(doc.getElementsByTagName('parsererror')).toHaveLength(0)
  expect(doc.querySelector('node')!.getAttribute('id')).toBe('TP53x&<"')
})

test('a Cancel that lands while answers are still downloading is not counted as a failure', async () => {
  const ids = Array.from({ length: 8 }, (_, i) => `c${i}`)
  vi.stubGlobal(
    'fetch',
    vi.fn(async (input: unknown, init?: RequestInit) => {
      const url = sentUrl(input)
      if (url.includes('/models')) return json(ids.map((id) => ({ gocam: `http://x/${id}` })))
      // headers arrive, the body never finishes until the request is aborted
      const signal = init!.signal!
      const body = new ReadableStream({
        start(c) {
          signal.addEventListener('abort', () =>
            c.error(new DOMException('The operation was aborted.', 'AbortError'))
          )
        },
      })
      return new Response(body, { status: 200, headers: { 'Content-Type': 'application/json' } })
    })
  )
  el('goModelFilter').value = ''
  const loading = goLoadModels()
  await vi.waitFor(() => expect(el('goStatus').textContent).toMatch(/Reading model titles/))
  await new Promise((r) => setTimeout(r, 50))
  dbCancel('go')
  await loading
  const models = goState.models as { titleFails?: number; titleTried?: boolean }[]
  expect(models.every((m) => !m.titleFails && !m.titleTried)).toBe(true)
})
