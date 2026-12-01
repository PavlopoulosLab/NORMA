import { expect, test } from 'vitest'
import config from '../vite.config'

test('the dev server proxies every backend relay, including /flame-api', () => {
  const proxied = Object.keys(config.server?.proxy ?? {})
  for (const p of ['/api', '/string-api', '/db-api', '/arena3d-api', '/flame-api'])
    expect(proxied).toContain(p)
})
