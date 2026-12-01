import { expect, test, vi } from 'vitest'

// Two nodes x and y that both belong to groups A and B, joined by one edge.
const fake = vi.hoisted(() => {
  const node = (id: string, groups: string[]) => ({ id: () => id, data: () => groups })
  const nodes = [node('x', ['A', 'B']), node('y', ['A', 'B'])]
  const edge = { data: (k: string) => ({ source: 'x', target: 'y' })[k] }
  const state = { loaded: null as null | Record<string, unknown> }
  return { nodes, edge, state }
})

vi.mock('./state', () => ({
  S: { activeGroups: new Set(['A', 'B']), nodeColorMap: {} },
}))
vi.mock('./network_state', () => ({
  UNGROUPED: '__ungrouped__',
  effectiveGroupsFor: (n: { data: () => string[] }) => n.data(),
  getUsedGroups: () => ['A', 'B'],
  groupLabel: (g: string) => g,
}))
vi.mock('./profiler', () => ({
  activeView: () => null,
  openInNewView: (_name: string, load: () => void) => load(),
}))
vi.mock('./arena3d', () => ({ applyGroupColorOverrides: () => {} }))
vi.mock('./cy', () => ({ cy: { nodes: () => fake.nodes } }))
vi.mock('./hulls', () => ({
  loadData: (data: Record<string, unknown>) => {
    fake.state.loaded = data
  },
}))
vi.mock('./layouts/controls', () => ({
  plural: (n: number, w: string) => `${n} ${w}s`,
  setStatus: () => {},
}))
vi.mock('./metrics', () => ({
  shownEdges: () => [fake.edge],
  shownNodes: () => fake.nodes,
}))
vi.mock('./wiring', () => ({ switchTab: () => {} }))

test('an edge between nodes sharing two groups counts once between those groups', async () => {
  const { openGroupNetwork } = await import('./group_network')
  openGroupNetwork()
  const data = fake.state.loaded as {
    edges: Array<{ source: string; target: string; connections: number }>
    nodes: Array<{ id: string; 'edges inside': number }>
  }
  expect(data.edges).toHaveLength(1)
  expect(data.edges[0].connections).toBe(1)
  expect(data.nodes.map((n) => n['edges inside'])).toEqual([1, 1])
})
