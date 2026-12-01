import { afterEach, expect, test, vi } from 'vitest'
import { cy } from './cy'
import * as metrics from './metrics'
import { S } from './state'
import { loadData } from './hulls'
import { formatStat, profileGraph, simpleGraph } from './wiring'
import { libSelection, normaLibrary } from './layouts/controls'
import {
  applyEdgeWidth,
  init,
  renderProfilerResults,
  restoreView,
  scheduleBundling,
  switchView,
  views,
} from './profiler'

vi.mock('./metrics', async (importOriginal) => ({
  ...(await importOriginal<typeof import('./metrics')>()),
  bundleAsync: vi.fn(async () => null),
}))
// needs the STRING panel built by its own init
vi.mock('./recording', async (importOriginal) => ({
  ...(await importOriginal<typeof import('./recording')>()),
  updateContextInfo: () => {},
}))

afterEach(() => {
  vi.restoreAllMocks()
})

test('edge widths by weight work for more edges than a spread call can take', () => {
  // far above the ~65k-125k argument limit of Math.min(...array)
  const n = 400_000
  const edges = Array.from({ length: n }, (_, i) => {
    const data: Record<string, unknown> = { weight: i % 1000 }
    return { data: (k: string, v?: unknown) => (v === undefined ? data[k] : (data[k] = v)) }
  })
  // the weights pass and the widths pass see the fake edges, the merge step the real canvas
  vi.spyOn(cy, 'edges')
    .mockReturnValueOnce(edges as never)
    .mockReturnValueOnce(edges as never)
  ;(document.getElementById('edgeWidthMode') as HTMLSelectElement).value = 'weight'
  ;(document.getElementById('edgeWidthMin') as HTMLInputElement).value = '1'
  ;(document.getElementById('edgeWidthMax') as HTMLInputElement).value = '8'
  try {
    expect(() => applyEdgeWidth()).not.toThrow()
  } finally {
    ;(document.getElementById('edgeWidthMode') as HTMLSelectElement).value = 'fixed'
  }
  expect(edges[0].data('edgeWidth')).toBe(1) // weight 0, the lowest
  expect(edges[999].data('edgeWidth')).toBe(8) // weight 999, the highest
})

// one network: a triangle a-b-c plus a tail c-d, so clustering differs by node
function profiledResult(name: string, ids: string[], pairs: [string, string][]) {
  const graph = simpleGraph(ids, pairs)
  return { name, graph, ids, dirEdges: [], isView: false, stats: profileGraph(graph) }
}

test('ranking by clustering coefficient shows the clustering values', () => {
  const r = profiledResult(
    'tri',
    ['a', 'b', 'c', 'd'],
    [
      ['a', 'b'],
      ['b', 'c'],
      ['a', 'c'],
      ['c', 'd'],
    ]
  )
  renderProfilerResults([r])
  const sel = document.getElementById('centralBy') as HTMLSelectElement
  sel.value = 'clustering'
  sel.dispatchEvent(new Event('change'))
  const table = sel.closest('section, div')!.parentElement!.querySelector('table.data')!
  const heads = [...table.querySelectorAll('th')].map((th) => th.textContent)
  expect(heads).toContain('Clustering')
  const col = heads.indexOf('Clustering')
  const rows = [...table.querySelectorAll('tbody tr')].map((tr) =>
    [...tr.querySelectorAll('td')].map((td) => td.textContent)
  )
  // a and b close a triangle (1), c half of its pairs (0.33), d has one neighbor
  expect(rows[0][col]).toBe(formatStat(1))
  expect(rows.every((row) => row.length === heads.length)).toBe(true)
  sel.value = 'degree'
  sel.dispatchEvent(new Event('change'))
  expect(
    [...document.querySelectorAll('#profResults th')].map((th) => th.textContent)
  ).not.toContain('Clustering')
})

test('community annotations keep node ids that contain commas', async () => {
  const r = profiledResult(
    'commas',
    ['TP53, isoform 2', 'MDM2', 'X', 'Y'],
    [
      ['TP53, isoform 2', 'MDM2'],
      ['X', 'Y'],
    ]
  )
  renderProfilerResults([r])
  ;(r as Record<string, unknown>).cmResult = { membership: [0, 0, 1, 1], sizes: [2, 2], count: 2 }
  const btn = [...document.querySelectorAll('#profResults button')].find(
    (b) => b.textContent === 'Add as annotation'
  ) as HTMLButtonElement
  btn.click()
  const anns = normaLibrary.annotation as unknown as {
    id: string
    parsed: { groups: { members: string[] }[] }
  }[]
  const entry = anns[anns.length - 1]
  expect(libSelection.annotation).toBe(entry.id)
  const members = entry.parsed.groups.map((g) => [...g.members].sort())
  expect(members).toContainEqual(['MDM2', 'TP53, isoform 2'])
  // and after a session save and reload (which re-reads files from their text)
  const { parsed: _parsed, ...saved } = entry as unknown as Record<string, unknown>
  void _parsed
  const { loadSession } = await import('./enrichment')
  try {
    loadSession({
      format: 'norma3-session',
      views: [],
      library: { network: [], annotation: [saved], colors: [] },
    })
  } catch {
    // the views part needs the whole page; files are rebuilt before it
  }
  const reloaded = (normaLibrary.annotation as unknown as typeof anns).find(
    (e) => e.id === entry.id
  )!
  expect(reloaded.parsed.groups.map((g) => [...g.members].sort())).toContainEqual([
    'MDM2',
    'TP53, isoform 2',
  ])
})

test('bundling strength 0% bundles weaker than the 50% default', async () => {
  vi.useFakeTimers()
  const bundleAsync = vi.mocked(metrics.bundleAsync)
  bundleAsync.mockClear()
  cy.elements().remove()
  cy.add([
    { data: { id: 'p' }, position: { x: 0, y: 0 } },
    { data: { id: 'q' }, position: { x: 100, y: 0 } },
    { data: { id: 'pq', source: 'p', target: 'q' } },
  ])
  const style = document.getElementById('edgeCurveStyle') as HTMLSelectElement
  const strength = document.getElementById('bundleStrength') as HTMLInputElement
  style.value = 'bundled'
  strength.value = '0'
  try {
    scheduleBundling(true)
    await vi.advanceTimersByTimeAsync(300)
  } finally {
    style.value = 'straight'
    strength.value = '50'
    vi.useRealTimers()
    cy.elements().remove()
  }
  expect(bundleAsync).toHaveBeenCalledTimes(1)
  expect(bundleAsync.mock.calls[0][1]).toEqual({ threshold: 0.85, iterations: 30 })
})

test('returning to 1x after switching views restores the exact positions', () => {
  // the modules are untyped (@ts-nocheck), so give the view list and state a loose shape
  const viewList = views as unknown as Record<string, unknown>[]
  const st = S as unknown as { activeViewId: string; DEFAULT_VIEW_CONFIG: object }
  init()
  viewList.length = 0
  viewList.push({
    id: 'vA',
    name: 'A',
    data: null,
    selection: { networks: [], annotation: '', colors: '' },
    state: { config: { ...st.DEFAULT_VIEW_CONFIG } },
  })
  st.activeViewId = 'vA'
  restoreView(viewList[0])
  loadData({
    nodes: ['n1', 'n2', 'n3', 'n4'].map((id) => ({ id })),
    edges: [
      { source: 'n1', target: 'n2' },
      { source: 'n2', target: 'n3' },
      { source: 'n3', target: 'n4' },
    ],
  })
  const start: Record<string, { x: number; y: number }> = {
    n1: { x: 0, y: 0 },
    n2: { x: 37, y: 11 },
    n3: { x: 80, y: -23 },
    n4: { x: 121, y: 5 },
  }
  cy.nodes().forEach((n) => {
    n.position(start[n.id()])
  })
  const slider = document.getElementById('spreadSlider') as HTMLInputElement
  slider.value = '1'
  slider.dispatchEvent(new Event('change'))
  expect(cy.getElementById('n4').position().x).not.toBeCloseTo(121, 3)
  viewList.push({
    id: 'vB',
    name: 'B',
    data: null,
    selection: { networks: [], annotation: '', colors: '' },
    state: { config: { ...st.DEFAULT_VIEW_CONFIG } },
  })
  switchView('vB')
  switchView('vA')
  // the base stays in memory and out of saved sessions
  expect(JSON.stringify(viewList[0].state)).not.toContain('spreadBase')
  slider.value = '0'
  slider.dispatchEvent(new Event('change'))
  cy.nodes().forEach((n) => {
    expect(n.position()).toEqual(start[n.id()])
  })
})
