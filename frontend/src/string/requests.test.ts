import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import { stringCall, stringState as untypedState, stringVersion } from './requests'

// requests.ts is untyped (@ts-nocheck); these are the fields Cancel uses
const stringState = untypedState as Omit<typeof untypedState, 'abort'> & {
  cancelled: boolean
  abort: AbortController | null
}

// What the Cancel button does (src/string/wiring.ts)
function clickCancel() {
  stringState.cancelled = true
  if (stringState.abort) stringState.abort.abort()
}

// A fetch that only settles when its signal is aborted, like a slow STRING
function hangingFetch() {
  return vi.fn(
    (_url: string, init: RequestInit) =>
      new Promise<Response>((_resolve, reject) => {
        init.signal?.addEventListener('abort', () =>
          reject(new DOMException('aborted', 'AbortError'))
        )
      })
  )
}

beforeEach(() => {
  ;(document.getElementById('stringConnect') as HTMLSelectElement).value = 'direct'
  ;(document.getElementById('stringAddress') as HTMLInputElement).value = 'https://string.test'
  Object.assign(stringState, { busy: true, cancelled: false, abort: null, lastCall: 0 })
  stringState.versions.clear()
})

afterEach(() => {
  vi.unstubAllGlobals()
})

test('Cancel during the version check stops the import instead of returning no version', async () => {
  const fetch = hangingFetch()
  vi.stubGlobal('fetch', fetch)
  const pending = stringVersion()
  await vi.waitFor(() => expect(fetch).toHaveBeenCalledTimes(1))
  clickCancel()
  await expect(pending).rejects.toThrow('Cancelled.')
})

test('Cancel during the one-second wait between calls stops before the next request', async () => {
  const fetch = hangingFetch()
  vi.stubGlobal('fetch', fetch)
  stringState.lastCall = Date.now()
  const started = Date.now()
  const pending = stringCall('network', { identifiers: 'TP53' })
  clickCancel()
  await expect(pending).rejects.toThrow('Cancelled.')
  expect(fetch).not.toHaveBeenCalled()
  expect(Date.now() - started).toBeLessThan(900)
})

test('a call made after Cancel is not sent', async () => {
  const fetch = hangingFetch()
  vi.stubGlobal('fetch', fetch)
  stringState.cancelled = true
  await expect(stringCall('get_string_ids', { identifiers: 'TP53' })).rejects.toThrow('Cancelled.')
  expect(fetch).not.toHaveBeenCalled()
})
