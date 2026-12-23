// Runs under real headless Chromium (see test/vitest.browser.config.ts): what a
// failed test adds to a color comes from a stylesheet, which jsdom does not apply.
import { mount } from '@vue/test-utils'
import { afterEach, describe, expect, test } from 'vitest'
import type { Value } from '../../src/lpm'
import { vectorToList } from '../../src/lpm'
import HtmlRenderer from '../../src/lpm/renderers/html'
import ValueRenderer from '../../src/lpm/renderers/vue/ValueRenderer.vue'
import { color_rgb } from '../../src/js/image/color'
import { test_testResultErrorExpected } from '../../src/js/test'
import '../../src/app/web/renderers'

// https://github.com/slag-plt/scamper/issues/785
//
// Two colors can differ and still look the same, so a failed test that drew only
// their squares would read as "expected this, received the very same".

/** Draws `v` with the Vue renderers. */
function renderInIde (v: Value): Promise<void> {
  mount(ValueRenderer, { props: { value: v }, attachTo: document.body })
  return Promise.resolve()
}

/** Draws `v` as the widget in a reading does, with the stylesheet it links. */
async function renderInReading (v: Value): Promise<void> {
  const styles = document.createElement('link')
  styles.rel = 'stylesheet'
  styles.href = '/css/scamper-transcript.css'
  const loaded = new Promise((resolve) => { styles.onload = resolve })
  const transcript = document.createElement('div')
  transcript.className = 'scamper-transcript'
  transcript.appendChild(HtmlRenderer.render(v))
  document.body.append(styles, transcript)
  await loaded
}

const renderers = [
  { name: 'the IDE', render: renderInIde },
  { name: 'a reading', render: renderInReading },
]

afterEach(() => { document.body.innerHTML = '' })

describe.each(renderers)('in $name', ({ render }) => {
  /** What the page writes after each color, where it writes anything. */
  const written = () => [...document.querySelectorAll('.color')]
    .map((e) => getComputedStyle(e, '::after').content)

  const orange = color_rgb(255, 128, 0)
  const nearlyOrange = color_rgb(255, 127, 0)

  test('a failed test says what each color is', async () => {
    await render(test_testResultErrorExpected('mix', orange, vectorToList([nearlyOrange])))
    expect(written()).toEqual(['" (rgb 255 128 0 255)"', '" (rgb 255 127 0 255)"'])
  })

  test('a color anywhere else is only its square', async () => {
    await render(vectorToList([orange, nearlyOrange]))
    expect(written()).toEqual(['none', 'none'])
  })
})
