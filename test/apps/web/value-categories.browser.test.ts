import { mount } from '@vue/test-utils'
import { getByRole, waitFor } from '@testing-library/dom'
import { afterEach, expect, test } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import type { Value } from '../../../src/lpm'
import HtmlRenderer from '../../../src/lpm/renderers/html'
import ValueRenderer from '../../../src/lpm/renderers/vue/ValueRenderer.vue'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { MockFileSystem } from '../../stubs/mock-file-system'
import TextRenderer from '../../../src/lpm/renderers/text'
import { query } from '../../dom'
import { runProgramValues } from '../../harness'

await initialize()

// Choosing how values are shown (#779) in the real IDE: jsdom paints no
// pictures and lays nothing out, and the output pane places its rows by hand.

let wrapper: ReturnType<typeof mount> | undefined

afterEach(() => {
  wrapper?.unmount()
  document.body.innerHTML = ''
  localStorage.clear()
})

/** Picks `label` from the View menu. */
async function pickFromView(label: string) {
  getByRole(document.body, 'menuitem', { name: 'View' }).click()
  const item = await waitFor(() =>
    getByRole(document.body, 'menuitemradio', { name: label }),
  )
  item.click()
}

const output = () => query(document.body, '[data-panel="output"]')
const rows = () =>
  [...output().querySelectorAll<HTMLElement>('.base-item')].map((row) =>
    row.getBoundingClientRect(),
  )

test('the output already there changes to text and back, with no gap or overlap', async () => {
  const fs = new MockFileSystem()
  await fs.saveFile('shapes.scm', '(import image)\n(circle 150 "solid" "red")\n(+ 1 2)')
  FS.setBackend(FS.localBackend(fs))
  wrapper = mount(IdeApp, { attachTo: document.body })
  const file = await waitFor(() =>
    getByRole(document.body, 'button', { name: 'Open shapes.scm' }),
  )
  file.click()
  await waitFor(() => { expect(rows()).toHaveLength(2) }, { timeout: 5000 })
  expect(output().querySelectorAll('canvas')).toHaveLength(1)
  await waitFor(() => { expect(rows()[0].height).toBeGreaterThan(150) })

  await pickFromView('Values as Text')
  await waitFor(() => {
    expect(output().querySelectorAll('canvas')).toHaveLength(0)
    // On as many lines as the width of the pane calls for (#457).
    expect(output().textContent.replace(/\s+/g, ' ')).toContain(
      '(ellipse 150 150 "solid"',
    )
    const [shape, sum] = rows()
    expect(shape.height).toBeLessThan(100)
    expect(sum.top).toBeGreaterThanOrEqual(shape.bottom - 1)
    // The caption of the sum is all there is between the two.
    expect(sum.top - shape.bottom).toBeLessThan(60)
  })

  await pickFromView('Values as Usual')
  await waitFor(() => {
    expect(output().querySelectorAll('canvas')).toHaveLength(1)
    const [shape, sum] = rows()
    expect(shape.height).toBeGreaterThan(150)
    expect(sum.top).toBeGreaterThanOrEqual(shape.bottom - 1)
  })
})

test.each([
  ['the IDE', (plot: Value) => {
    wrapper = mount(ValueRenderer, { props: { value: plot }, attachTo: document.body })
  }],
  ['a page', (plot: Value) => { document.body.append(HtmlRenderer.render(plot)) }],
])('drawing a plot in %s leaves its text as it was', async (_where, draw) => {
  const [plot] = await runProgramValues(
    '(import data) (plot-linear (dataset-line "a" (list 1 2 3)))',
  )
  const before = TextRenderer.render(plot)
  expect(before).toContain('"type" "linear"')
  draw(plot)
  await waitFor(() => {
    expect(document.querySelector('canvas')?.height).toBeGreaterThan(0)
  })
  expect(TextRenderer.render(plot)).toBe(before)
})
