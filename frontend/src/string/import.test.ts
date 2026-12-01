import { beforeEach, expect, test, vi } from 'vitest'
import { STRING_CHANNELS } from '../view3d/export'

const calls = vi.hoisted(() => ({ cancelAt: '', methods: [] as string[] }))

vi.mock('../profiler', () => ({ openInNewView: vi.fn() }))
vi.mock('./ui_state', () => ({
  updateStringUI: () => {},
  stringSettings: () => ({
    names: ['TP53', 'MDM2'],
    taxon: '9606',
    speciesLabel: 'human',
    networkType: 'functional',
    addNodes: 0,
    threshold: 0.4,
    channels: STRING_CHANNELS,
    edgeMode: 'combined',
    annotMode: 'annotation',
    fdr: 0.05,
    categories: ['Process'],
    otherCategories: false,
    maxTerms: 30,
    minGroup: 2,
    descriptions: true,
  }),
}))
// STRING answers instantly; the Cancel button is "clicked" during the call named in cancelAt
vi.mock('./requests', async (importOriginal) => {
  const real = await importOriginal<typeof import('./requests')>()
  const cancelDuring = (method: string) => {
    calls.methods.push(method)
    if (method === calls.cancelAt) {
      ;(real.stringState as { cancelled?: boolean }).cancelled = true
      throw new Error('Cancelled.')
    }
  }
  return {
    ...real,
    stringVersion: vi.fn(async () => {
      cancelDuring('version')
      return { version: '12.0', address: null }
    }),
    stringCall: vi.fn(async (method: string, params: Record<string, string>) => {
      cancelDuring(method === 'get_string_ids' && !params.echo_query ? 'descriptions' : method)
      if (method === 'network')
        return [
          {
            stringId_A: '9606.P1',
            stringId_B: '9606.P2',
            preferredName_A: 'TP53',
            preferredName_B: 'MDM2',
            score: 0.9,
          },
        ]
      if (method === 'get_string_ids' && params.echo_query)
        return [
          { queryItem: 'TP53', stringId: '9606.P1', preferredName: 'TP53' },
          { queryItem: 'MDM2', stringId: '9606.P2', preferredName: 'MDM2' },
        ]
      return []
    }),
  }
})

const { runStringImport } = await import('./import')
const { openInNewView } = await import('../profiler')
const { normaLibrary: untypedLibrary } = await import('../layouts/controls')
// controls.ts is untyped (@ts-nocheck): the entry fields these tests read
const normaLibrary = untypedLibrary as unknown as Record<string, { name: string }[]>

beforeEach(() => {
  vi.mocked(openInNewView).mockClear()
  calls.methods = []
})

test('an import nobody cancels opens the network in a new view', async () => {
  calls.cancelAt = ''
  await runStringImport()
  expect(openInNewView).toHaveBeenCalledTimes(1)
})

test.each(['version', 'descriptions', 'functional_annotation'])(
  'Cancel during the %s call stops the import without opening a view',
  async (method) => {
    calls.cancelAt = method
    const before = Object.values(normaLibrary)
      .flatMap((list) => list.map((e) => e.name))
      .filter((n) => n.startsWith('STRING '))
    await runStringImport()
    expect(openInNewView).not.toHaveBeenCalled()
    expect(calls.methods.at(-1)).toBe(method)
    expect(document.getElementById('stringStatus')!.textContent).toContain('Cancelled.')
    // nothing half-imported is left in the Files lists
    const ids = Object.values(normaLibrary).flatMap((list) => list.map((e) => e.name))
    expect(ids.filter((n) => n.startsWith('STRING '))).toEqual(before)
  }
)
