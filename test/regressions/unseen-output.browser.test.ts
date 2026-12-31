import { getByRole, queryByRole, waitFor } from '@testing-library/dom'
import { page, userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import { createApp } from 'vue'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import '../../src/app/web/index.css'
import '../../src/app/web/renderers'
import { required } from '../dom'
import { MockFileSystem } from '../stubs/mock-file-system'

// A program runs by itself after each pause in typing, and nothing told what it printed
// out of sight: behind another tab, or below what the output was scrolled to.

await initialize()

const LINES = 200
const program = Array.from({ length: LINES }, (_, i) => `"value ${i.toString()}"`).join('\n')

let app: ReturnType<typeof createApp> | undefined

/** Opens a file with `src` in it, in a page that is `width` wide. */
async function open(src: string, width = 1200) {
  await page.viewport(width, 700)
  localStorage.clear()
  const fs = new MockFileSystem()
  await fs.saveFile('test.scm', src)
  FS.setBackend(FS.localBackend(fs))
  document.body.innerHTML = '<div id="app"></div>'
  app = createApp(IdeApp)
  app.mount('#app')
  await waitFor(() => { button('Open test.scm') })
  await userEvent.click(button('Open test.scm'))
  await waitFor(() => { expect(said()).toMatch(/^Ran/) })
  await frames(5)
}

beforeEach(() => { app = undefined })
afterEach(async () => {
  app?.unmount()
  document.body.innerHTML = ''
  await page.viewport(1200, 800)
})

const button = (name: string | RegExp) => getByRole(document.body, 'button', { name })
const newBelow = () => queryByRole(document.body, 'button', { name: 'New output below' })
const find = (selector: string) =>
  required(document.querySelector<HTMLElement>(selector), selector)
const output = () => find('.output-scroll')
const said = () => find('[aria-live="polite"].sr-only').textContent.trim()

const frames = async (count: number) => {
  for (let i = 0; i < count; i++) await new Promise(requestAnimationFrame)
}

/** Types `text` at the end of the program, and waits until that has run and `said` so. */
async function typeAtEnd(text: string, outcome: string) {
  await userEvent.click(find('.cm-content'))
  await userEvent.keyboard('{Control>}{End}{/Control}')
  await userEvent.keyboard(text)
  await waitFor(() => { expect(said()).toBe(outcome) }, { timeout: 5000 })
  await frames(5)
}

/** Whether `el` is within what the output shows. */
function isInView(el: Element): boolean {
  const { top, bottom } = el.getBoundingClientRect()
  const box = output().getBoundingClientRect()
  return top >= box.top - 1 && bottom <= box.bottom + 1
}

test('an error far below is counted at the top, and a click goes there', async () => {
  await open(program)
  expect(queryByRole(document.body, 'button', { name: /\d errors?$/ })).toBeNull()
  await typeAtEnd('{Enter}(car null)', `Ran: ${LINES.toString()} results, 1 error on line ${(LINES + 1).toString()}`)
  expect(document.querySelector('.output-scroll .error')).toBeNull()

  await userEvent.click(button('1 error'))
  await waitFor(() => { expect(document.activeElement).toBe(find('.output-scroll .error')) })
  expect(isInView(find('.output-scroll .error'))).toBe(true)
  // It stays, as the error can be scrolled away again.
  expect(button('1 error')).toBeVisible()
})

test('a run that prints more than the last one says that it goes on below', async () => {
  await open(program)
  // Not for a file that has only just been opened.
  expect(newBelow()).toBeNull()
  await typeAtEnd('{Enter}"last"', `Ran: ${(LINES + 1).toString()} results`)
  await waitFor(() => { expect(newBelow()).not.toBeNull() })
  expect(output().scrollTop).toBe(0)

  // Tab gets to it before it gets to what is in the output.
  const source = getByRole(document.body, 'switch', { name: 'Show source with output' })
  source.focus()
  await userEvent.tab()
  expect(document.activeElement).toBe(newBelow())
  await userEvent.keyboard('{Enter}')
  await waitFor(() => { expect(newBelow()).toBeNull() })
  await waitFor(() => { expect(output().textContent).toContain('"last"') })
  expect(document.activeElement).toBe(output())

  // The end has been seen, so the same output is not new.
  output().scrollTop = 0
  await frames(5)
  await userEvent.click(find('.cm-content'))
  expect(output()).not.toHaveAttribute('tabindex')
  await userEvent.keyboard('{Control>}{Enter}{/Control}')
  await frames(30)
  expect(newBelow()).toBeNull()
})

test('new output that is in view needs no button', async () => {
  await open('1')
  await typeAtEnd('{Enter}2', 'Ran: 2 results')
  await waitFor(() => { expect(output().textContent).toContain('2') })
  expect(newBelow()).toBeNull()
})

test('the tab of an output that is out of sight says what is new in it', async () => {
  await open('1', 700)
  const tab = (name: string) => getByRole(document.body, 'tab', { name })
  await waitFor(() => { tab('Output new results') })

  await userEvent.click(tab('Output new results'))
  await waitFor(() => { tab('Output') })
  await userEvent.click(tab('Source'))
  await typeAtEnd(' ; the same', 'Ran: 1 result')
  await frames(60)
  tab('Output')

  await typeAtEnd('{Enter}(car null)', 'Ran: 1 result, 1 error on line 2')
  await waitFor(() => { tab('Output 1 error') })
})

test('so does the button of an output that is minimized', async () => {
  await open('1')
  // Not with the mouse: without the page's style sheets, the editor covers the menu, and
  // what has only an icon has no size.
  getByRole(document.body, 'menuitem', { name: 'View' }).click()
  await waitFor(() => { getByRole(document.body, 'menuitem', { name: 'Float Output' }).click() })
  await waitFor(() => { button('Minimize Output').click() })
  await waitFor(() => { button('Output') })
  await typeAtEnd('{Enter}2', 'Ran: 2 results')
  await waitFor(() => { button('Output new results') })
})
