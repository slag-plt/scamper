import { mount } from '@vue/test-utils'
import { getByRole, waitFor } from '@testing-library/dom'
import { afterEach, expect, test } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { query } from '../../dom'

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
    expect(output().textContent).toContain('(ellipse 150 150 "solid"')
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
