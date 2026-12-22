import { mount } from '@vue/test-utils'
import { EditorView } from '@codemirror/view'
import { startCompletion } from '@codemirror/autocomplete'
import { getByRole, waitFor } from '@testing-library/dom'
import { afterEach, expect, test } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { query, required } from '../../dom'

await initialize()

// The editor's services on a definition that is still being typed (#804), in the
// real editor: jsdom has no layout for a suggestion list or an underline.
const SRC = `(define helper 1)

(define f
  (lambda (count)
    (+ cou

(define after (helper 2))
`

let wrapper: ReturnType<typeof mount> | undefined

afterEach(() => {
  wrapper?.unmount()
  document.body.innerHTML = ''
  localStorage.clear()
})

test('an unfinished definition has suggestions, one underline, and a tree', async () => {
  const fs = new MockFileSystem()
  await fs.saveFile('f.scm', SRC)
  FS.setBackend(FS.localBackend(fs))
  wrapper = mount(IdeApp, { attachTo: document.body })
  const file = await waitFor(() =>
    getByRole(document.body, 'button', { name: 'Open f.scm' }),
  )
  file.click()
  await waitFor(() => {
    expect(query(document.body, '.cm-content').textContent).toContain('helper')
  })
  const view = required(
    EditorView.findFromDOM(query(document.body, '.cm-editor')),
    'an editor',
  )

  // What is unfinished is underlined where it begins, and `cou` is not a name.
  await waitFor(() => {
    const marked = [...document.querySelectorAll('.cm-lintRange')]
    expect(marked.map((m) => m.textContent)).toEqual(['(', 'cou'])
    const at = view.posAtDOM(marked[0])
    expect(at).toBe(SRC.indexOf('(define f'))
  })

  // The parameter of the function being typed is suggested.
  view.focus()
  view.dispatch({ selection: { anchor: SRC.indexOf('cou\n') + 3 } })
  startCompletion(view)
  await waitFor(() => {
    const labels = [...document.querySelectorAll('.cm-completionLabel')]
    expect(labels.map((l) => l.textContent)).toContain('count')
  })

  // The tree has the definitions on both sides of it.
  getByRole(document.body, 'button', { name: /syntax tree/i }).click()
  await waitFor(() => {
    const panel = query(document.body, '[data-ast-outline]')
    for (const name of ['helper', 'f', 'after']) {
      getByRole(panel, 'button', { name: new RegExp(`^Name ${name},`) })
    }
  })
  expect(document.body.textContent).toContain(
    'This "(" is never closed: 3 closing brackets are missing. (line 3, column 1)',
  )
})
