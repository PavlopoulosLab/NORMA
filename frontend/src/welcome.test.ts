import { afterEach, expect, test, vi } from 'vitest'

// A minimal stand-in for the Cytoscape core: it records the listeners
// welcome.ts registers and counts how often the node count is read.
const fake = vi.hoisted(() => {
  const handlers: Record<string, Array<() => void>> = {}
  let nodeCount = 0
  const state = { nodeReads: 0 }
  const cy = {
    on(events: string, fn: () => void) {
      for (const e of events.split(' ')) (handlers[e] ||= []).push(fn)
    },
    nodes() {
      state.nodeReads++
      return { length: nodeCount }
    },
  }
  const emit = (e: string) => (handlers[e] || []).forEach((fn) => fn())
  const setNodes = (n: number) => {
    nodeCount = n
  }
  return { cy, emit, setNodes, state }
})

vi.mock('./cy', () => ({ cy: fake.cy }))
vi.mock('./side_panel', () => ({ expandSidePanel: () => {} }))
vi.mock('./side_tabs', () => ({ switchSideTab: () => {} }))
vi.mock('./wiring', () => ({ switchTab: () => {} }))

afterEach(() => vi.unstubAllGlobals())

test('adding or removing many elements checks the empty state once per frame', async () => {
  const frames: Array<() => void> = []
  vi.stubGlobal('requestAnimationFrame', (fn: () => void) => frames.push(fn))
  const { init } = await import('./welcome')
  init()
  const card = document.getElementById('emptyState') as HTMLElement

  fake.setNodes(5000)
  for (let i = 0; i < 5000; i++) fake.emit('add')
  expect(frames).toHaveLength(1)
  frames.splice(0).forEach((fn) => fn())
  expect(fake.state.nodeReads).toBe(1)
  expect(card.hidden).toBe(true)

  // After the frame runs, the next batch schedules a fresh check.
  fake.setNodes(0)
  for (let i = 0; i < 5000; i++) fake.emit('remove')
  expect(frames).toHaveLength(1)
  frames.splice(0).forEach((fn) => fn())
  expect(fake.state.nodeReads).toBe(2)
  expect(card.hidden).toBe(false)
})
