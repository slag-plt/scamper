import { describe, expect, test } from 'vitest'
import { mount } from '@vue/test-utils'
import { Value, vectorToList } from '../../src/lpm'
import HtmlRenderer from '../../src/lpm/renderers/html'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import { color_hsv, color_rgb } from '../../src/js/image/color'
// Registers the image library's custom renderers on the shared renderers.
import '../../src/app/web/renderers'

// https://github.com/slag-plt/scamper/issues/785
//
// A color used to be a block with its components written across it, which took
// a line of its own and so broke up a list of colors. It is now a small square
// of the color, with the components in its tooltip and accessible name.

const renderers: { name: string, render: (v: Value) => HTMLElement }[] = [
  { name: 'HTML', render: (v) => {
    const root = document.createElement('div')
    root.appendChild(HtmlRenderer.render(v))
    return root
  } },
  { name: 'Vue', render: (v) => {
    const root = document.createElement('div')
    mount(ValueRenderer, { props: { value: v }, attachTo: root })
    return root
  } },
]

describe.each(renderers)('the $name renderer', ({ render }) => {
  /** The squares drawn for `v`, one for each color in it. */
  const squares = (v: Value): HTMLElement[] =>
    [...render(v).querySelectorAll<HTMLElement>('[role=img] > span')]

  test.each([
    { what: 'an rgb', color: color_rgb(255, 128, 0), label: '(rgb 255 128 0 255)' },
    { what: 'a translucent rgb', color: color_rgb(255, 128, 0, 64), label: '(rgb 255 128 0 64)' },
    { what: 'an hsv', color: color_hsv(300, 100, 50, 128), label: '(hsv 300 100 50 128)' },
  ])('names $what by the call that makes it, without showing it', ({ color, label }) => {
    const drawn = render(color).querySelector<HTMLElement>('[role=img]')
    expect(drawn?.getAttribute('aria-label')).toBe(label)
    expect(drawn?.title).toBe(label)
    expect(drawn?.textContent).toBe('')
  })

  test('fills the square with the color', () => {
    expect(squares(color_rgb(255, 128, 0))[0].style.backgroundColor).toBe('rgb(255, 128, 0)')
    expect(squares(color_hsv(300, 100, 100))[0].style.backgroundColor).toBe('rgb(255, 0, 255)')
  })

  // Painted over white rather than the page, so it looks the same in both
  // themes (#456). A 25%-alpha red over white is a pale pink.
  test('paints a translucent color over white', () => {
    expect(squares(color_rgb(255, 0, 0, 64))[0].style.backgroundColor).toBe('rgb(255, 191, 191)')
  })

  // The reading widget does not define `--border`, and without one a white
  // square cannot be seen on a white page.
  test('gives the square a border even where the page defines no color for it', () => {
    expect(squares(color_rgb(255, 255, 255))[0].style.border).toMatch(/var\(--border, .+\)/)
  })

  test('draws the colors of a list inline', () => {
    const colors = vectorToList([color_rgb(255, 0, 0), color_rgb(0, 0, 255)])
    const drawn = squares(colors)
    expect(drawn).toHaveLength(2)
    for (const square of drawn) {
      expect(square.parentElement?.tagName).toBe('SPAN')
      expect(square.style.display).toBe('inline-block')
    }
    expect(render(colors).textContent).toBe('(list  )')
  })
})
