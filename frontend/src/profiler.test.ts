import { afterEach, expect, test, vi } from 'vitest'
import { cy } from './cy'
import { applyEdgeWidth } from './profiler'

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
