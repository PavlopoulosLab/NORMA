import { expect, test } from 'vitest'
import { cy } from '../cy'
import { el3, net3d } from './state'
import { runLayout3d } from './layouts'
import { reset3dForNewData, restore3d } from './tab'

const button = () => el3('btnRun3d') as HTMLButtonElement

test('switching to a laid-out view during a 3D layout leaves Run usable', async () => {
  cy.elements().remove()
  net3d.active = false
  const run = runLayout3d('fr3d')
  expect(button().disabled).toBe(true)
  // view B already has its 3D layout: restore3d only renders it
  restore3d({ pos: {}, hasLayout: true })
  await run
  expect(button().disabled).toBe(false)
})

test('new data during a 3D layout leaves Run usable and clears the busy note', async () => {
  cy.elements().remove()
  net3d.active = false
  const run = runLayout3d('fr3d')
  const status = document.getElementById('layout3dStatus') as HTMLElement
  status.innerHTML = '<div class="note busy">Computing the 3D layout…</div>'
  reset3dForNewData()
  await run
  expect(button().disabled).toBe(false)
  expect(status.textContent).toBe('')
})
