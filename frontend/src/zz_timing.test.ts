import { test } from 'vitest'
import { runCommunityAlgorithm } from './clustering/mcl'
test('timing', () => {
  for (const [n, deg] of [[10000, 8], [3000, 16]]) {
    let s = 7
    const rnd = () => ((s = (s * 1103515245 + 12345) % 2147483648) / 2147483648)
    const adj: number[][] = Array.from({ length: n }, () => [])
    const seen = new Set<string>()
    let m = 0
    while (m < (n * deg) / 2) {
      const a = Math.floor(rnd() * n), b = Math.floor(rnd() * n)
      const k = a < b ? a + ',' + b : b + ',' + a
      if (a === b || seen.has(k)) continue
      seen.add(k); adj[a].push(b); adj[b].push(a); m++
    }
    for (const algo of ['leiden', 'mcl']) {
      const t = performance.now()
      const r = runCommunityAlgorithm({ n, m, adj }, algo)
      console.log(`TIMING ${algo} n=${n} deg=${deg}: ${((performance.now() - t) / 1000).toFixed(2)} s, ${r.count} communities, Q=${r.modularity.toFixed(3)}`)
    }
  }
}, 600000)
