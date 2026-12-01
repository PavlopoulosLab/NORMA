import { describe, expect, test } from 'vitest'
import { runCommunityAlgorithm } from './mcl'

// Two 4-cliques joined by a single edge: every algorithm must find the two cliques.
function twoCliques() {
  const edges: [number, number][] = []
  for (const base of [0, 4])
    for (let i = 0; i < 4; i++) for (let j = i + 1; j < 4; j++) edges.push([base + i, base + j])
  edges.push([3, 4])
  const adj: number[][] = Array.from({ length: 8 }, () => [])
  for (const [a, b] of edges) {
    adj[a].push(b)
    adj[b].push(a)
  }
  return { n: 8, m: edges.length, adj }
}

describe.each(['louvain', 'leiden', 'lpa', 'walktrap', 'mcl'])('%s', (algo) => {
  test('separates two cliques', () => {
    const r = runCommunityAlgorithm(twoCliques(), algo)
    expect(r.count).toBe(2)
    const m = Array.from(r.membership as Int32Array)
    expect(new Set(m.slice(0, 4)).size).toBe(1)
    expect(new Set(m.slice(4)).size).toBe(1)
    expect(m[0]).not.toBe(m[7])
    expect(r.sizes).toEqual([4, 4])
    // 13 edges; each clique: 12/26 - (13/26)^2
    expect(r.modularity).toBeCloseTo(2 * (12 / 26 - (13 / 26) ** 2), 6)
  })

  test('is deterministic', () => {
    const a = runCommunityAlgorithm(twoCliques(), algo)
    const b = runCommunityAlgorithm(twoCliques(), algo)
    expect(Array.from(a.membership as Int32Array)).toEqual(Array.from(b.membership as Int32Array))
  })
})

test('a graph without edges is one community per node', () => {
  const r = runCommunityAlgorithm({ n: 3, m: 0, adj: [[], [], []] }, 'leiden')
  expect(r.count).toBe(3)
  expect(Number.isNaN(r.modularity)).toBe(true)
})

test('unknown algorithm throws', () => {
  expect(() => runCommunityAlgorithm(twoCliques(), 'nope')).toThrow(/Unknown community algorithm/)
})

// ---- regression tests from the 2026-12 code review ----

function graphOf(n: number, edges: [number, number][]) {
  const adj: number[][] = Array.from({ length: n }, () => [])
  for (const [a, b] of edges) {
    adj[a].push(b)
    adj[b].push(a)
  }
  return { n, m: edges.length, adj }
}

function clique(base: number, k: number): [number, number][] {
  const e: [number, number][] = []
  for (let i = 0; i < k; i++) for (let j = i + 1; j < k; j++) e.push([base + i, base + j])
  return e
}

// seeded two-block random graph
function twoBlocks(size: number, pIn: number, pOut: number) {
  let s = 12345
  const rnd = () => ((s = (s * 1103515245 + 12345) % 2147483648) / 2147483648)
  const e: [number, number][] = []
  for (let i = 0; i < 2 * size; i++)
    for (let j = i + 1; j < 2 * size; j++)
      if (rnd() < (Math.floor(i / size) === Math.floor(j / size) ? pIn : pOut)) e.push([i, j])
  return graphOf(2 * size, e)
}

describe('MCL', () => {
  test('keeps a clique together (attractors tie exactly)', () => {
    expect(runCommunityAlgorithm(graphOf(5, clique(0, 5)), 'mcl').count).toBe(1)
    expect(runCommunityAlgorithm(graphOf(2, [[0, 1]]), 'mcl').count).toBe(1)
  })

  test('two disjoint 4-cliques are two clusters', () => {
    const r = runCommunityAlgorithm(graphOf(8, [...clique(0, 4), ...clique(4, 4)]), 'mcl')
    expect(r.count).toBe(2)
    expect(r.sizes).toEqual([4, 4])
  })

  test('dense blocks are not shattered into singletons', () => {
    const r = runCommunityAlgorithm(twoBlocks(400, 0.5, 0.005), 'mcl')
    expect(r.count).toBeLessThanOrEqual(4)
    expect(r.modularity).toBeGreaterThan(0.4)
  })
})

describe('Leiden', () => {
  test('merges beyond the first level, like Louvain', () => {
    const edges: [number, number][] = []
    const k = 5,
      rings = 30
    for (let c = 0; c < rings; c++) {
      edges.push(...clique(c * k, k))
      edges.push([c * k, ((c + 1) % rings) * k + 1])
    }
    const g = graphOf(k * rings, edges)
    const leiden = runCommunityAlgorithm(g, 'leiden')
    const louvain = runCommunityAlgorithm(g, 'louvain')
    expect(leiden.count).toBeLessThan(rings)
    expect(leiden.modularity).toBeGreaterThanOrEqual(louvain.modularity - 0.02)
  })

  test('a path is not left as dozens of small pieces', () => {
    const edges: [number, number][] = []
    for (let i = 0; i < 199; i++) edges.push([i, i + 1])
    const r = runCommunityAlgorithm(graphOf(200, edges), 'leiden')
    expect(r.count).toBeLessThan(30)
    expect(r.modularity).toBeGreaterThan(0.8)
  })
})
