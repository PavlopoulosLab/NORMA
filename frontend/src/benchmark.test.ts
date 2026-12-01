import { afterEach, beforeEach, expect, test, vi } from 'vitest'

// A fake clock: each animation frame costs 50 ms, a layout itself costs 1 ms.
const fake = vi.hoisted(() => {
  const state = { now: 0, onLayout: null as null | (() => void), tsv: '' }
  const graph = {
    nodeIds: ['a', 'b', 'c', 'd'],
    edges: [
      { source: 'a', target: 'b' },
      { source: 'c', target: 'd' },
    ],
    groupMembers: new Map([
      ['A', ['a', 'b']],
      ['B', ['c', 'd']],
    ]),
    groupsOf: new Map([
      ['a', ['A']],
      ['b', ['A']],
      ['c', ['B']],
      ['d', ['B']],
    ]),
  }
  const positions = () => {
    state.now += 1
    state.onLayout?.()
    return {
      a: { x: 0, y: 0 },
      b: { x: 1, y: 0 },
      c: { x: 10, y: 0 },
      d: { x: 11, y: 0 },
    }
  }
  return { state, graph, positions }
})

vi.mock('./state', () => ({ S: {} }))
vi.mock('./profiler', () => ({ activeView: () => null }))
vi.mock('./layouts/input', () => ({
  applyLocalLayoutsAfter: (_g: unknown, pos: unknown) => pos,
  blockGroupLayout: async () => fake.positions(),
  collectLayoutGraph: () => fake.graph,
  strategyGravity: async () => fake.positions(),
  strategySuperNodes: async () => fake.positions(),
  strategyVirtualNodes: async () => fake.positions(),
}))
vi.mock('./metrics', () => ({
  computeSubLayout: vi.fn(() => fake.positions()),
  computeSubLayoutAsync: async () => fake.positions(),
  makeLayoutProgress: () => null,
  normalizeSpacing: (pos: unknown) => pos,
  targetNodeSpacing: () => 1,
}))
vi.mock('./layouts/controls', () => ({
  downloadText: (_name: string, text: string) => {
    fake.state.tsv = text
  },
  fileStem: (s: string) => s,
  nextPaint: async () => {
    fake.state.now += 50
  },
  plural: (n: number, w: string) => `${n} ${w}s`,
  setLayoutMode: () => {},
  setStatus: () => {},
}))
vi.mock('./network_state', () => ({ escapeHtml: (s: string) => s }))
vi.mock('./clustering/mapping', () => ({
  groupSeparation: () => ({ silhouette: 1, intruders: 0, overlap: 0 }),
}))
vi.mock('./topology_fidelity', () => ({
  topologyFidelity: () => ({ neighbourhood: 1, stress: 0 }),
}))
vi.mock('./layouts/run', () => ({ runActiveLayout: () => {} }))
vi.mock('./wiring', () => ({ switchTab: () => {} }))

beforeEach(() => {
  document.body.innerHTML = `
    <button id="btnBench">Benchmark layouts</button>
    <input id="benchRepeats" value="1">
    <div id="benchResults"></div>
    <button id="btnBenchTsv" disabled></button>
    <select id="strategyAlgorithm"><option value="fr">fr</option></select>
    <input id="groupForce" value="10">
    <input id="groupClusterRadius" value="1">
    <select id="localGroupLayout"><option value="circle">circle</option></select>`
  fake.state.now = 0
  fake.state.onLayout = null
  fake.state.tsv = ''
  vi.spyOn(performance, 'now').mockImplementation(() => fake.state.now)
})

afterEach(() => vi.restoreAllMocks())

// The Time column measures the layout only, not the status repaint after it.
test('benchmark time excludes the frame wait after each layout', async () => {
  const { runLayoutBenchmark, benchmarkTsv } = await import('./benchmark')
  await runLayoutBenchmark()
  benchmarkTsv()
  const rows = fake.state.tsv.trim().split('\n').slice(1)
  expect(rows.length).toBeGreaterThan(0)
  for (const row of rows) {
    const cols = row.split('\t')
    expect(cols[1]).toBe('1')
    expect(Number(cols[2])).toBeLessThan(10)
  }
})

// Stop during the first repeat skips the remaining repeats of that layout.
test('stop interrupts the remaining repeats of the current layout', async () => {
  const { runLayoutBenchmark } = await import('./benchmark')
  const { computeSubLayout } = await import('./metrics')
  vi.mocked(computeSubLayout).mockClear()
  ;(document.getElementById('benchRepeats') as HTMLInputElement).value = '5'
  fake.state.onLayout = () => {
    fake.state.onLayout = null
    runLayoutBenchmark() // a second click while running means Stop
  }
  await runLayoutBenchmark()
  expect(computeSubLayout).toHaveBeenCalledTimes(1)
  expect(document.getElementById('btnBench')!.textContent).toBe('Benchmark layouts')
})
