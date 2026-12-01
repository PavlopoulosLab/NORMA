import { afterEach, expect, test } from 'vitest'
import { cy } from '../cy'
import { buildSvg, svgEsc } from './svg'

const pie = Object.fromEntries(
  Array.from({ length: 16 }, (_, i) => [
    [`pieColor${i + 1}`, '#000'],
    [`pieSize${i + 1}`, 0],
  ]).flat()
)
const node = (id: string, x: number) => ({
  data: { id, color: '#f00', size: 20, shape: 'ellipse', labelPx: 12, ...pie },
  position: { x, y: 0 },
})

afterEach(() => {
  cy.elements().remove()
})

// the <text> element whose content is `label`
const labelTag = (svg: string, label: string) =>
  svg.split('\n').find((l) => l.startsWith('<text') && l.endsWith(`>${label}</text>`))

test('SVG labels fade with their element, like Cytoscape draws them', async () => {
  cy.add([
    node('a', 0),
    node('c', 100),
    { data: { id: 'e1', source: 'a', target: 'c', type: 'x', color: '#00f' } },
  ])
  cy.$id('c').addClass('dimmed') // node.dimmed: opacity 0.12
  cy.$id('e1').style('label', 'edgeL') // edge: opacity 0.85
  const svg = await buildSvg({ area: 'all', scale: 1 }).text()
  expect(labelTag(svg, 'c')).toContain(' opacity="0.12"')
  expect(labelTag(svg, 'a')).not.toContain('opacity=')
  expect(labelTag(svg, 'edgeL')).toContain(' opacity="0.85"')
})

test('the SVG escaper drops control characters XML 1.0 does not allow', async () => {
  expect(svgEsc('a\u0000b\u0008c\u000Bd\u000Ce\u001Ff\t\n\r<&>"')).toBe(
    'abcdef\t\n\r&lt;&amp;&gt;&quot;'
  )
  cy.add(node('x\u000By', 0))
  const svg = await buildSvg({ area: 'all', scale: 1 }).text()
  expect(svg).not.toMatch(/\u000B/)
  expect(new DOMParser().parseFromString(svg, 'image/svg+xml').querySelector('parsererror')).toBe(
    null
  )
})
