import { mount } from '@vue/test-utils'
import { EditorView } from '@codemirror/view'
import { getByRole, queryAllByRole, waitFor } from '@testing-library/dom'
import { page, userEvent } from 'vitest/browser'
import { afterEach, beforeEach, expect, test } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { query, required } from '../../dom'

// The file drawer's search (#832) in the real editor and at the drawer's real
// width: jsdom has neither.

await initialize()

const FAR_DOWN = 200
const LONG = `${'; filler\n'.repeat(FAR_DOWN)}(define a-procedure-with-a-very-long-name (lambda (x) (shout x)))`

let wrapper: ReturnType<typeof mount> | undefined
let fs: MockFileSystem

beforeEach(async () => {
  localStorage.clear()
  await page.viewport(1200, 800)
  fs = new MockFileSystem()
  await fs.saveFile('a-file-with-quite-a-long-name-indeed.scm', LONG)
  await fs.saveFile('other.scm', '(+ 1 2)')
  await fs.saveFile('shout.scm', '(+ 3 4)')
  FS.setBackend(FS.localBackend(fs))
  wrapper = mount(IdeApp, { attachTo: document.body })
  await waitFor(() => { expect(rows()).toHaveLength(3) })
})

afterEach(() => {
  wrapper?.unmount()
  document.body.innerHTML = ''
})

const drawer = () => query(document.body, '.file-drawer')
const rows = () => queryAllByRole(drawer(), 'button', { name: /^Open / })
const field = () => getByRole<HTMLInputElement>(document.body, 'searchbox')
const box = (selector: string) => query(document.body, selector).getBoundingClientRect()

test('the icon, then the button that clears, sits at the right of the field', async () => {
  const inField = (selector: string) => {
    const { left, right, top, bottom } = field().getBoundingClientRect()
    const it = box(selector)
    expect(it.left).toBeGreaterThan((left + right) / 2)
    expect(it.right).toBeLessThanOrEqual(right)
    expect(it.top).toBeGreaterThanOrEqual(top)
    expect(it.bottom).toBeLessThanOrEqual(bottom)
  }
  inField('.search-icon')
  await userEvent.type(field(), 'shout')
  inField('.search-clear')
})

test('the text found is in view, however long its line', async () => {
  await userEvent.type(field(), 'shout')
  await waitFor(() => { expect(rows()).toHaveLength(2) })
  const { left, right } = drawer().getBoundingClientRect()
  const found = box('.file-line mark')
  expect(found.left).toBeGreaterThan(left)
  expect(found.right).toBeLessThan(right)
  expect(drawer().scrollWidth).toBe(drawer().clientWidth)
})

test('opening a match selects it in the editor and brings it into view', async () => {
  await userEvent.type(field(), 'shout')
  await waitFor(() => { expect(rows()).toHaveLength(2) })
  await userEvent.click(rows()[0])

  const view = await waitFor(() => {
    const it = required(EditorView.findFromDOM(query(document.body, '.cm-editor')), 'an editor')
    const { from, to } = it.state.selection.main
    expect(it.state.sliceDoc(from, to)).toBe('shout')
    return it
  })
  await waitFor(() => { expect(view.hasFocus).toBe(true) })
  const { from } = view.state.selection.main
  expect(view.state.doc.lineAt(from).number).toBe(FAR_DOWN + 1)
  const at = required(view.coordsAtPos(from), 'the match on the screen')
  const pane = view.scrollDOM.getBoundingClientRect()
  expect(at.top).toBeGreaterThanOrEqual(pane.top)
  expect(at.bottom).toBeLessThanOrEqual(pane.bottom)
})

test('a match that is slow to open does not take the focus from the field', async () => {
  await userEvent.type(field(), 'shout')
  await waitFor(() => { expect(rows()).toHaveLength(2) })
  // Only the first read is slow, which is the one that opens the file.
  let arrive = () => { /* set once the file is asked for */ }
  const load = fs.loadFile.bind(fs)
  fs.loadFile = async (name) => {
    fs.loadFile = load
    await new Promise<void>((resolve) => { arrive = resolve })
    return load(name)
  }
  await userEvent.click(rows()[0])
  await userEvent.click(field())
  arrive()

  // Selected all the same, but what is typed next goes to the field.
  const view = required(EditorView.findFromDOM(query(document.body, '.cm-editor')), 'an editor')
  await waitFor(() => {
    const { from, to } = view.state.selection.main
    expect(view.state.sliceDoc(from, to)).toBe('shout')
  })
  await userEvent.keyboard('!')
  expect(field().value).toBe('shout!')
  expect(view.state.doc.toString()).toBe(LONG)
})

test('Esc clears the search', async () => {
  await userEvent.type(field(), 'shout')
  await waitFor(() => { expect(rows()).toHaveLength(2) })
  await userEvent.keyboard('{Escape}')
  await waitFor(() => { expect(rows()).toHaveLength(3) })
  expect(field().value).toBe('')
})
