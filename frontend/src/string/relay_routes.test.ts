import { afterEach, beforeEach, expect, test, vi } from 'vitest'

// The server's ping when STRING's relay is off but the others are on
const ping = {
  norma_proxy: true,
  relays: { string: false, databases: true, arena3d: true, flame: false },
}

beforeEach(() => {
  vi.resetModules()
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => new Response(JSON.stringify(ping), { status: 200 }))
  )
})

afterEach(() => {
  vi.unstubAllGlobals()
})

test('the database, Arena3D and Flame relays follow their own switches, not STRING', async () => {
  const req = await import('./requests')
  const select = document.getElementById('stringConnect') as HTMLSelectElement
  select.value = 'direct' // the STRING-only Connect choice must not matter
  expect(await req.resolveRelayRoute('databases')).toBe('proxy')
  expect(await req.resolveRelayRoute('arena3d')).toBe('proxy')
  expect(await req.resolveRelayRoute('flame')).toBe('direct')
  select.value = 'auto'
})

test('STRING goes direct when only the other relays are on', async () => {
  const req = await import('./requests')
  ;(document.getElementById('stringConnect') as HTMLSelectElement).value = 'auto'
  expect(await req.resolveStringRoute()).toBe('direct')
})

test('a relay turned off in the page settings goes direct', async () => {
  const { NORMA_CFG } = await import('../config')
  NORMA_CFG.features.relays.databases = false
  const req = await import('./requests')
  expect(await req.resolveRelayRoute('databases')).toBe('direct')
  NORMA_CFG.features.relays.databases = true
})

test('a failed ping is asked again on the next call instead of being kept', async () => {
  const req = await import('./requests')
  let calls = 0
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => {
      calls++
      if (calls === 1) throw new TypeError('network down')
      return new Response(JSON.stringify(ping), { status: 200 })
    })
  )
  expect(await req.resolveRelayRoute('databases')).toBe('direct')
  expect(await req.resolveRelayRoute('databases')).toBe('proxy')
  expect(calls).toBe(2)
})

test('a ping answered with a page that is not JSON is final, not asked again', async () => {
  const req = await import('./requests')
  let calls = 0
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => {
      calls++
      return new Response('<!doctype html><title>NORMA</title>', { status: 200 })
    })
  )
  expect(await req.resolveRelayRoute('databases')).toBe('direct')
  expect(await req.resolveRelayRoute('flame')).toBe('direct')
  expect(calls).toBe(1)
})

test('a relay the ping announced but that does not answer is dropped', async () => {
  const req = await import('./requests')
  expect(await req.resolveRelayRoute('databases')).toBe('proxy')
  await req.markRelayMissing('databases')
  expect(await req.resolveRelayRoute('databases')).toBe('direct')
  expect(await req.resolveRelayRoute('arena3d')).toBe('proxy')
})
