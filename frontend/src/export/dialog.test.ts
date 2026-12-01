import { afterEach, expect, test, vi } from 'vitest'

// The browser's encoder decides the bytes; Safari has no WebP encoder and
// returns a PNG from canvas.toBlob('image/webp').
const encoded = vi.hoisted(() => ({ type: 'image/png' }))
vi.mock('./raster', async (orig) => ({
  ...(await orig<typeof import('./raster')>()),
  renderExportCanvas: () => document.createElement('canvas'),
  canvasToBlob: async () => new Blob([new Uint8Array(8)], { type: encoded.type }),
}))

import { cy } from '../cy'
import { init } from './dialog'

init()

afterEach(() => {
  cy.elements().remove()
  vi.restoreAllMocks()
})

async function saveWebp() {
  cy.add({ data: { id: 'a' }, position: { x: 0, y: 0 } })
  ;(document.querySelector('input[name="imgFormat"][value="webp"]') as HTMLInputElement).checked =
    true
  ;(document.getElementById('imgFileName') as HTMLInputElement).value = 'network'
  ;(document.getElementById('imgLegend') as HTMLInputElement).checked = false
  let saved = ''
  vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(function (
    this: HTMLAnchorElement
  ) {
    saved = this.download
  })
  URL.createObjectURL = () => 'blob:x'
  URL.revokeObjectURL = () => {}
  document.getElementById('btnImgSave')!.click()
  await vi.waitFor(() => expect(saved).not.toBe(''))
  return { saved, status: document.getElementById('imgStatus')!.textContent }
}

test('a WebP export the browser could only encode as PNG is saved as .png, with a note', async () => {
  encoded.type = 'image/png'
  const { saved, status } = await saveWebp()
  expect(saved).toBe('network.png')
  expect(status).toContain('Saved network.png')
  expect(status).toContain('cannot write WebP')
})

test('a real WebP export keeps the .webp name', async () => {
  encoded.type = 'image/webp'
  const { saved, status } = await saveWebp()
  expect(saved).toBe('network.webp')
  expect(status).not.toContain('cannot write WebP')
})
