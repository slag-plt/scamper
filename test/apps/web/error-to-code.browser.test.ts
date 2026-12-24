import { mount } from '@vue/test-utils'
import { EditorView } from '@codemirror/view'
import { fireEvent, getByRole, queryAllByRole, waitFor } from '@testing-library/dom'
import { page, userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { liveEvaluation } from '../../../src/app/web/run-prefs'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { query, required } from '../../dom'

// An error in the output and the code it is about, in the real editor and the
// real output pane (#43, #783): neither has a layout in jsdom.

await initialize()

const SRC = `(define shout
  (lambda (s)
    (string-upcase s)))
(shout "hi")
(shout 5)
(+ 1 "a")`

const MOVING = `(import reactive)
(reactive-scene 0 (lambda (t) (car t)) (lambda (msg t) (+ t 1)) (on-timer 20))`

let wrapper: ReturnType<typeof mount> | undefined

beforeEach(async () => {
  localStorage.clear()
  // So that an edit stays unrun until a test runs it.
  liveEvaluation.value = false
  await page.viewport(1200, 800)
  const fs = new MockFileSystem()
  await fs.saveFile('shout.scm', SRC)
  await fs.saveFile('other.scm', '(+ 1 2)')
  await fs.saveFile('moving.scm', MOVING)
  FS.setBackend(FS.localBackend(fs))
  wrapper = mount(IdeApp, { attachTo: document.body })
  await open('shout.scm', 'shout')
  run()
  await waitFor(() => { expect(errors()).toHaveLength(2) })
})

afterEach(() => {
  wrapper?.unmount()
  document.body.innerHTML = ''
})

async function open(name: string, contents: string) {
  const file = await waitFor(() =>
    getByRole(document.body, 'button', { name: `Open ${name}` }),
  )
  file.click()
  await waitFor(() => {
    expect(query(document.body, '.cm-content').textContent).toContain(contents)
  })
}

const run = () => { getByRole(document.body, 'button', { name: 'Run' }).click() }

const view = () =>
  required(EditorView.findFromDOM(query(document.body, '.cm-editor')), 'an editor')

const errors = () => [...document.querySelectorAll<HTMLElement>('[data-panel="output"] .error')]

/** The text of the elements in the editor that `selector` finds. */
const marked = (selector: string) =>
  [...document.querySelectorAll(`.cm-content ${selector}`)].map((e) => e.textContent).join('|')

const underlined = () => marked('.cm-lintRange-error')

test('an error in the output is underlined in the code until an edit', async () => {
  expect(errors()[0].textContent).toContain('string-upcase: expected a string as the first argument, received 5')
  expect(errors()[0].textContent).toContain('in (string-upcase 5), called in (shout 5)')
  await waitFor(() => {
    expect(underlined()).toBe('(string-upcase s)|(+ 1 "a")')
  })
  view().dispatch({ changes: { from: SRC.length, insert: ' ' } })
  await waitFor(() => { expect(underlined()).toBe('') })
})

test('it is gone from another file', async () => {
  await waitFor(() => { expect(underlined()).not.toBe('') })
  await open('other.scm', '(+ 1 2)')
  await waitFor(() => { expect(underlined()).toBe('') })
})

test('pointing at an error marks its code, and a click goes there', async () => {
  await userEvent.hover(errors()[0])
  await waitFor(() => { expect(marked('.cm-error-mark')).toBe('(string-upcase s)') })
  await userEvent.hover(errors()[1])
  await waitFor(() => { expect(marked('.cm-error-mark')).toBe('(+ 1 "a")') })

  await userEvent.click(errors()[0])
  const { from, to } = view().state.selection.main
  expect(SRC.slice(from, to)).toBe('(string-upcase s)')
  await waitFor(() => { expect(view().hasFocus).toBe(true) })
})

test('the keyboard can go there too', async () => {
  const place = queryAllByRole(errors()[1], 'button')[0]
  place.focus()
  await waitFor(() => { expect(marked('.cm-error-mark')).toBe('(+ 1 "a")') })
  await userEvent.keyboard('{Enter}')
  const { from, to } = view().state.selection.main
  expect(SRC.slice(from, to)).toBe('(+ 1 "a")')
})

test('after an edit, an error leads nowhere until the next run', async () => {
  view().dispatch({ changes: { from: 0, insert: '\n' } })
  await waitFor(() => { expect(queryAllByRole(errors()[0], 'button')).toEqual([]) })
  fireEvent.click(errors()[0])
  expect(view().state.selection.main.empty).toBe(true)
  run()
  await waitFor(() => { expect(underlined()).toBe('(string-upcase s)|(+ 1 "a")') })
  await waitFor(() => { expect(queryAllByRole(errors()[0], 'button')).toHaveLength(1) })
})

test('an animation that fails at every frame is underlined once, with its call', async () => {
  await open('moving.scm', 'reactive-scene')
  run()
  await waitFor(() => { expect(errors().length).toBeGreaterThan(0) })
  expect(errors()[0].textContent).toMatch(/in \(car [\d.]+\), called in \(\(lambda \(t\) \.\.\.\) [\d.]+\)/)
  await waitFor(() => { expect(underlined()).toBe('(car t)') })
})
