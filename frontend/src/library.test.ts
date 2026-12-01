import { beforeAll, expect, test, vi } from 'vitest'
import { addNormaEntry, libSelection, normaLibrary } from './layouts/controls'
import { refreshLibraryView } from './library'
import { cy } from './cy'
import { S } from './state'
import { UNGROUPED } from './network_state'
import { init as initStringImporter } from './string/wiring'
import { buildGroupLegend } from './hulls'
import { exportNormaAnnotation } from './export_norma'

// Node and group names that are also Object.prototype members must behave
// like any other name. Each test uses its own node names: cytoscape 3.34
// cannot remove a node with such an id (its remove() tracks ids in a plain
// object), so a node from an earlier test can still be on the canvas.

// the STRING importer's checkboxes are read whenever the view changes
beforeAll(() => initStringImporter())

function resetLibrary() {
  normaLibrary.network.length = 0
  normaLibrary.annotation.length = 0
  normaLibrary.colors.length = 0
  libSelection.networks.clear()
  libSelection.annotation = ''
  libSelection.colors = ''
  S.currentLibView = null
}

test('a node named "constructor" is shown without an annotation', () => {
  resetLibrary()
  const net = addNormaEntry('network', 'proto', 'Source\tTarget\nconstructor\tfoo\n', '', null, {})
  libSelection.networks.add(net.id)
  expect(() => refreshLibraryView()).not.toThrow()
  expect(cy.nodes().map((n) => n.id())).toEqual(['constructor', 'foo'])
  expect(cy.getElementById('constructor').data('groups')).toEqual([UNGROUPED])
})

test('annotation members, groups and kept positions named like Object.prototype members', () => {
  resetLibrary()
  const net = addNormaEntry(
    'network',
    'proto',
    'Source\tTarget\ntoString\t__proto__\nhasOwnProperty\tvalueOf\nisPrototypeOf\ttoString\n',
    '',
    null,
    {}
  )
  Object.assign(net, { nodePositions: { hasOwnProperty: { x: 10, y: 20 } } })
  const ann = addNormaEntry(
    'annotation',
    'proto groups',
    'toString\ttoString,__proto__\nconstructor\thasOwnProperty,toString\n',
    '',
    null,
    {}
  )
  libSelection.networks.add(net.id)
  libSelection.annotation = ann.id
  expect(() => refreshLibraryView()).not.toThrow()
  expect(cy.nodes().map((n) => n.id())).toEqual(
    expect.arrayContaining(['toString', '__proto__', 'hasOwnProperty', 'valueOf', 'isPrototypeOf'])
  )
  expect(cy.getElementById('toString').data('groups')).toEqual(['toString', 'constructor'])
  expect(cy.getElementById('__proto__').data('groups')).toEqual(['toString'])
  expect(cy.getElementById('hasOwnProperty').data('groups')).toEqual(['constructor'])
  expect(cy.getElementById('valueOf').data('groups')).toEqual([UNGROUPED])
  // group colors are real colors, not inherited Object.prototype functions
  expect(typeof S.nodeColorMap['constructor']).toBe('string')
  expect(typeof S.nodeColorMap['toString']).toBe('string')
  expect(cy.getElementById('hasOwnProperty').position()).toEqual({ x: 10, y: 20 })
  expect(Number.isFinite(cy.getElementById('toString').position('x'))).toBe(true)

  // same networks, annotation removed: groups are updated in place
  libSelection.annotation = ''
  expect(() => refreshLibraryView()).not.toThrow()
  expect(cy.getElementById('toString').data('groups')).toEqual([UNGROUPED])
  expect(typeof S.nodeColorMap['constructor']).not.toBe('function')
})

test('the group legend and the annotation export count groups named like Object.prototype members', async () => {
  resetLibrary()
  const net = addNormaEntry(
    'network',
    'proto2',
    'Source\tTarget\nalpha1\tbeta1\nbeta1\tgamma1\n',
    '',
    null,
    {}
  )
  const ann = addNormaEntry(
    'annotation',
    'proto2 groups',
    'toString\talpha1,beta1\nconstructor\tgamma1\n',
    '',
    null,
    {}
  )
  libSelection.networks.add(net.id)
  libSelection.annotation = ann.id
  refreshLibraryView()
  expect(() => buildGroupLegend()).not.toThrow()
  const legend = document.getElementById('nodeGroupLegend')!.textContent || ''
  expect(legend).toContain('toString')
  expect(legend).not.toMatch(/NaN|function/)
  // the export saves the file through a link click; capture its text instead
  const saved: string[] = []
  const origCreate = URL.createObjectURL
  URL.createObjectURL = vi.fn((b: Blob) => {
    void b.text().then((t) => saved.push(t))
    return 'blob:test'
  })
  URL.revokeObjectURL = vi.fn()
  try {
    expect(() => exportNormaAnnotation()).not.toThrow()
    await new Promise((r) => setTimeout(r, 0))
  } finally {
    URL.createObjectURL = origCreate
  }
  expect(saved.join('')).toMatch(/toString\talpha1,beta1/)
  expect(saved.join('')).toMatch(/constructor\tgamma1/)
})
