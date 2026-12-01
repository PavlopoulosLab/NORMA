import { expect, test, vi } from 'vitest'

vi.mock('./cy', () => ({ SELECTION_YELLOW: '#ff0', setStyle: () => {} }))
vi.mock('./parallel_edges', () => ({ applyEdgeMerge: () => {} }))
vi.mock('./profiler', () => ({ updateLabelStyle: () => {} }))

test('an unknown theme name falls back to White, the selector default', async () => {
  const themes = await import('./themes')
  themes.applyTheme('white')
  const white = themes.currentTheme
  themes.applyTheme('Dark')
  expect(themes.currentTheme).toBe(white)
  expect(document.documentElement.style.getPropertyValue('--bg')).toBe('#ffffff')
  expect((document.getElementById('themeSelect') as HTMLSelectElement).value).toBe('white')
})
