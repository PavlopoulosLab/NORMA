import { expect, test } from 'vitest'
import { normalizeSpacing } from './metrics'

type Pos = Record<string, { x: number; y: number }>

function gridLayout(side: number, step: number): Pos {
  const pos: Pos = {}
  for (let i = 0; i < side; i++)
    for (let j = 0; j < side; j++) pos[`n${i * side + j}`] = { x: i * step, y: j * step }
  return pos
}

test('normalizeSpacing sets the neighbour distance on a small grid', () => {
  const out = normalizeSpacing(gridLayout(20, 3), 64)
  expect(Math.hypot(out.n1.x - out.n0.x, out.n1.y - out.n0.y)).toBeCloseTo(64, 6)
})

test('normalizeSpacing measures neighbours among all nodes on large layouts', () => {
  // 10,000 nodes: above the 1500-node sampling threshold.
  const out = normalizeSpacing(gridLayout(100, 7), 64)
  expect(Math.hypot(out.n1.x - out.n0.x, out.n1.y - out.n0.y)).toBeCloseTo(64, 6)
})

test('normalizeSpacing ignores coincident nodes on large layouts', () => {
  const pos = gridLayout(50, 2)
  for (let i = 0; i < 2500; i++) pos[`dup${i}`] = { ...pos[`n${i}`] }
  const out = normalizeSpacing(pos, 40)
  expect(Math.hypot(out.n1.x - out.n0.x, out.n1.y - out.n0.y)).toBeCloseTo(40, 6)
})

test('normalizeSpacing grid search matches a brute-force search on random layouts', () => {
  let seed = 7
  const rand = () => (seed = (seed * 16807) % 2147483647) / 2147483647
  for (const [w, h] of [
    [1000, 1000],
    [5000, 3],
  ]) {
    const pos: Pos = {}
    for (let i = 0; i < 4000; i++) pos[`n${i}`] = { x: rand() * w, y: rand() * h }
    const ids = Object.keys(pos)
    const k = Math.ceil(ids.length / 1500)
    const nn = ids
      .filter((_, i) => i % k === 0)
      .map((a) => {
        let best = Infinity
        for (const b of ids) {
          if (b !== a) best = Math.min(best, Math.hypot(pos[a].x - pos[b].x, pos[a].y - pos[b].y))
        }
        return best
      })
      .sort((a, b) => a - b)
    const expected = 10 / nn[Math.floor(nn.length / 2)]
    const out = normalizeSpacing(pos, 10)
    expect(out.n5.x / pos.n5.x).toBeCloseTo(expected, 9)
  }
})
