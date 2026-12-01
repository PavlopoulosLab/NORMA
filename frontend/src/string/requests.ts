// @ts-nocheck
// ponytail: split verbatim from the former single-file script; typed one file at a time (remove @ts-nocheck as it lands)
import { STRING_CALLER, STRING_PRIOR } from '../view3d/export'
import { readTextWithProgress } from '../layouts/controls'
import { NORMA_CFG } from '../config'

/* ---------- requests ---------- */
export const stringState = { busy: false, abort: null, lastCall: 0, versions: new Map() }

// How requests reach STRING: through server.py's relay (same origin, so no
// cross-site restrictions) or directly from the browser.
export const stringRoute = { mode: null, checked: false }

export async function resolveStringRoute() {
  const choice = document.getElementById('stringConnect').value
  if (choice !== 'auto') {
    stringRoute.mode = choice
    return choice
  }
  if (stringRoute.checked) return stringRoute.mode
  stringRoute.checked = true
  stringRoute.mode = 'direct'
  if (/^https?:$/.test(location.protocol)) {
    try {
      const ctl = new AbortController()
      const t = setTimeout(() => ctl.abort(), 2500)
      const r = await fetch('string-api/ping', { signal: ctl.signal, cache: 'no-store' })
      clearTimeout(t)
      const j = r.ok ? await r.json() : null
      // the ping also answers when only the other relays are on
      if (j && j.norma_proxy && !(j.relays && j.relays.string === false)) stringRoute.mode = 'proxy'
    } catch (e) {
      /* no relay: go direct */
    }
  }
  updateStringConnectState()
  return stringRoute.mode
}

// The Arena3D, Flame and database relays each follow their own switch
// (relays.<name> in the settings and on the server), not the STRING Connect choice.
let serverRelays = null

export async function resolveRelayRoute(name) {
  if (NORMA_CFG.features.relays[name] === false) return 'direct'
  if (!/^https?:$/.test(location.protocol)) return 'direct'
  if (!serverRelays)
    serverRelays = (async () => {
      let r
      try {
        const ctl = new AbortController()
        const t = setTimeout(() => ctl.abort(), 2500)
        r = await fetch('string-api/ping', { signal: ctl.signal, cache: 'no-store' })
        clearTimeout(t)
      } catch {
        // a timeout or network error is not an answer: go direct this time,
        // but ask again on the next call instead of keeping the failure
        serverRelays = null
        return {}
      }
      try {
        // any answer is final: an error status or a page that is not the
        // NORMA ping (e.g. a static host serving norma.html for every path)
        // means there is no relay here
        const j = r.ok ? await r.json() : null
        if (!j || !j.norma_proxy) return {}
        // older servers answer the ping without the list: all relays on
        return j.relays || { string: true, arena3d: true, flame: true, databases: true }
      } catch {
        return {} // answered, but not with JSON: no NORMA relay
      }
    })()
  return (await serverRelays)[name] ? 'proxy' : 'direct'
}

// A relay the ping announced but whose answers don't come from NORMA (e.g. a
// reverse proxy that forwards the ping but not db-api/): use the direct route
// from now on.
export async function markRelayMissing(name) {
  const known = serverRelays ? await serverRelays : {}
  serverRelays = Promise.resolve({ ...known, [name]: false })
}

// A link a relay answered with, if it is a plain web address (else null).
// It is loaded into a tab this page opened, where a javascript: or data:
// link would run with this page's origin.
export function webUrl(u) {
  try {
    const url = new URL(String(u))
    return url.protocol === 'http:' || url.protocol === 'https:' ? url.href : null
  } catch {
    return null
  }
}

// A blank tab opened during the click (so pop-up blockers let it through),
// cut off from this page before it is pointed anywhere else.
export function openBlankTab(message) {
  const tab = window.open('', '_blank')
  if (tab) {
    try {
      tab.opener = null
    } catch {
      /* blocked */
    }
    try {
      tab.document.write(message)
    } catch {
      /* cross-origin or blocked */
    }
  }
  return tab
}

export function updateStringConnectState() {
  const el = document.getElementById('stringConnectState')
  if (!el) return
  const choice = document.getElementById('stringConnect').value
  const mode = choice === 'auto' ? stringRoute.mode : choice
  el.textContent = !mode
    ? 'Decided at the first request.'
    : mode === 'proxy'
      ? 'Requests go through this server to STRING.'
      : 'Requests go from the browser straight to STRING.'
}

export function stringBase() {
  const raw = (document.getElementById('stringAddress').value || 'https://string-db.org')
    .trim()
    .replace(/\/+$/, '')
  return /^https?:\/\//i.test(raw) ? raw : 'https://' + raw
}

export async function stringCall(method, params, { onBytes = null } = {}) {
  // Cancel aborts this controller, so it is in place before the first await
  const controller = new AbortController()
  stringState.abort = controller
  const checkCancelled = () => {
    if (stringState.cancelled) throw new Error('Cancelled.')
  }
  checkCancelled()
  // one second between calls, as STRING asks (Cancel ends the wait early)
  const wait = stringState.lastCall + 1050 - Date.now()
  if (wait > 0)
    await new Promise((r) => {
      const t = setTimeout(r, wait)
      controller.signal.addEventListener('abort', () => (clearTimeout(t), r()), { once: true })
    })
  checkCancelled()
  stringState.lastCall = Date.now()
  // The body is sent as a plain string: some environments pass fetch
  // requests on with postMessage, which can't copy URLSearchParams objects.
  const body = new URLSearchParams({ ...params, caller_identity: STRING_CALLER }).toString()
  const route = await resolveStringRoute()
  checkCancelled()
  const url =
    route === 'proxy'
      ? `string-api/json/${method}?upstream=${encodeURIComponent(stringBase())}`
      : `${stringBase()}/api/json/${method}`
  const timer = setTimeout(() => controller.abort(), 90000)
  let response
  try {
    // a form-encoded POST with a plain-text body is a "simple" request: no CORS preflight
    response = await fetch(url, {
      method: 'POST',
      headers: { 'Content-Type': 'application/x-www-form-urlencoded;charset=UTF-8' },
      body,
      signal: controller.signal,
    })
  } catch (err) {
    if (err.name === 'AbortError')
      throw new Error(
        stringState.cancelled
          ? 'Cancelled.'
          : 'STRING did not answer within 90 seconds. Try again, or ask for fewer interactors.'
      )
    throw new Error(
      route === 'proxy'
        ? `The server relay could not be reached (${err.message}). Check that server.py is still running, or choose Connect: Directly.`
        : `STRING could not be reached (${err.message}). Check the internet connection. The most reliable setup is to run NORMA with server.py, which passes requests on to STRING; see the README.`
    )
  } finally {
    clearTimeout(timer)
  }
  const text = await readTextWithProgress(response, onBytes)
  if (!response.ok) {
    if (route === 'proxy') {
      if (response.status === 502 && /could not be reached from this server/.test(text))
        throw new Error(`${text.slice(0, 200)} Check the server's internet connection.`)
      // a plain web server answers relay requests with its own (non-JSON) error page
      if (!/^\s*[\[{]/.test(text))
        throw new Error(
          'This server has no STRING relay. Start NORMA with server.py, or choose Connect: Directly.'
        )
    }
    if (response.status === 404)
      throw new Error('STRING found none of the given names for this organism.')
    let detail = ''
    try {
      const j = JSON.parse(text)
      detail = (Array.isArray(j) ? j[0] : j)?.message || ''
    } catch (e) {
      detail = text.slice(0, 160)
    }
    throw new Error(
      `STRING answered with an error (${response.status})${detail ? ': ' + detail : ''}.`
    )
  }
  try {
    return JSON.parse(text)
  } catch (e) {
    throw new Error('STRING sent an answer that is not JSON. The STRING address may be wrong.')
  }
}

export async function stringVersion() {
  const base = stringBase()
  if (stringState.versions.has(base)) return stringState.versions.get(base)
  try {
    const res = await stringCall('version', {})
    const v = Array.isArray(res) ? res[0] : res
    const info = { version: v && v.string_version, address: v && v.string_stable_address }
    stringState.versions.set(base, info)
    return info
  } catch (err) {
    if (stringState.cancelled) throw err
    return { version: null, address: null }
  }
}

/* ---------- scores ---------- */
// STRING's rule for combining channel scores: remove the prior from each
// channel, combine as independent evidence, then add the prior back.
export function combineStringScores(scores) {
  let miss = 1
  scores.forEach((s) => {
    if (!(s > 0)) return
    const noPrior = Math.max(0, (s - STRING_PRIOR) / (1 - STRING_PRIOR))
    miss *= 1 - noPrior
  })
  const combined = 1 - miss
  return combined + STRING_PRIOR * (1 - combined)
}

export function scoreValue(v) {
  const x = Number(v)
  if (!Number.isFinite(x)) return 0
  return x > 1 ? x / 1000 : x // accept 0-1 or 0-1000 scales
}
