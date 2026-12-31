import { getByRole, waitFor } from '@testing-library/dom'
import { userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import { createApp } from 'vue'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import { autoSuggest } from '../../src/app/web/editor-prefs'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import '../../src/app/web/index.css'
import '../../src/app/web/renderers'
import { query } from '../dom'
import { MockFileSystem } from '../stubs/mock-file-system'

// After `(string-`, the editor took the empty text after the hyphen for the word, and
// offered `-`, `*` and `/`. And Step was off right after a statement, where one is after
// typing it.

await initialize()

let app: ReturnType<typeof createApp>

beforeEach(async () => {
  localStorage.clear()
  const fs = new MockFileSystem()
  await fs.saveFile('f.scm', '(define sum-of (lambda (a b) (+ a b)))\n\n')
  FS.setBackend(FS.localBackend(fs))
  document.body.innerHTML = '<div id="app"></div>'
  app = createApp(IdeApp)
  app.mount('#app')
  await userEvent.click(await waitFor(() => button('Open f.scm')))
  await waitFor(() => { expect(code()).toContain('sum-of') })
  await userEvent.click(query(document.body, '.cm-content'))
  await userEvent.keyboard('{Control>}{End}{/Control}')
})

afterEach(() => {
  app.unmount()
  document.body.innerHTML = ''
  autoSuggest.value = false
})

const button = (name: string) => getByRole<HTMLButtonElement>(document.body, 'button', { name })
const code = () => query(document.body, '.cm-content').innerText
const lastLine = () => code().trimEnd().split('\n').at(-1)
const offered = () =>
  [...document.querySelectorAll('.cm-completionLabel')].map((e) => e.textContent)
const isOffered = (name: string) =>
  waitFor(() => { expect(offered()).toContain(name) })

/** Takes what is offered first, for which the editor wants the list to be there a moment. */
async function take() {
  await new Promise((resolve) => setTimeout(resolve, 150))
  await userEvent.keyboard('{Enter}')
}

test('names are offered by all that is typed of them, hyphens included', async () => {
  await userEvent.keyboard('(string-')
  expect(offered()).toEqual([])
  await userEvent.keyboard('{Control>} {/Control}')
  await isOffered('string-append')
  expect(offered().every((name) => name.startsWith('string-'))).toBe(true)
  await userEvent.keyboard('app')
  await waitFor(() => { expect(offered()[0]).toBe('string-append') })
  await take()
  await waitFor(() => { expect(lastLine()).toBe('(string-append)') })
})

test('suggestions while typing go on after a hyphen', async () => {
  autoSuggest.value = true
  await userEvent.keyboard('(sum')
  await isOffered('sum-of')
  let wasClosed = false
  const watching = setInterval(() => { wasClosed ||= offered().length === 0 }, 5)
  await userEvent.keyboard('-')
  await waitFor(() => { expect(lastLine()).toBe('(sum-)') })
  await new Promise((resolve) => setTimeout(resolve, 300))
  clearInterval(watching)
  expect(wasClosed).toBe(false)
  expect(offered()[0]).toBe('sum-of')
  await take()
  await waitFor(() => { expect(lastLine()).toBe('(sum-of)') })
})

test('Step takes the statement that was just typed, and is off on an empty line', async () => {
  const step = () => button('Step statement')
  expect(step().disabled).toBe(true)
  // The editor adds the closing bracket, and typing it steps over that one.
  await userEvent.keyboard('(sum-of 3 4)')
  await waitFor(() => { expect(step().disabled).toBe(false) })
  await userEvent.click(step())
  await waitFor(() => {
    expect(query(document.body, '[data-panel="trace"]').textContent).toContain('sum-of')
  })
  expect(document.querySelector('dialog[open]')).toBeNull()
})
