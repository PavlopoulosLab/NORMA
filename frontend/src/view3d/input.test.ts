import { expect, test } from 'vitest'
import { net3d } from './state'
import { pickEdge3d } from './input'

const pick = (x: number, y: number) => pickEdge3d(x, y) as { id: string } | null

test('a click inside a thick edge picks it over a thin edge nearby', () => {
  ;(net3d as { projEdges: unknown[] }).projEdges = [
    { id: 'thick', ax: 0, ay: 0, bx: 100, by: 0, width: 12 },
    { id: 'thin', ax: 0, ay: 10, bx: 100, by: 10, width: 1 },
  ]
  expect(pick(50, 5)?.id).toBe('thick')
  expect(pick(50, 12)?.id).toBe('thin')
  expect(pick(50, 30)).toBeNull()
})
