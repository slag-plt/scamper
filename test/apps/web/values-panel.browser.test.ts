import { mount } from '@vue/test-utils'
import { EditorView } from '@codemirror/view'
import { getByRole, waitFor } from '@testing-library/dom'
import { afterEach, expect, test } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { query, required } from '../../dom'

await initialize()

// Highlighting in the real editor, which jsdom has no layout for: that the
// highlight is what gets asked about, and that the code asked about stays
// underlined beside its values.
const SRC = `;;; (fib n) -> number?
;;;   n : number?
;;; The nth Fibonacci number.
;;; @example (fib 3) -> 2
(define fib
  (lambda (n)
    (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))`

let wrapper: ReturnType<typeof mount> | undefined

afterEach(() => {
  wrapper?.unmount()
  document.body.innerHTML = ''
  localStorage.clear()
})

test('highlighting an expression and asking shows its values beside the code', async () => {
  const fs = new MockFileSystem()
  await fs.saveFile('fib.scm', SRC)
  FS.setBackend(FS.localBackend(fs))
  wrapper = mount(IdeApp, { attachTo: document.body })
  const file = await waitFor(() =>
    getByRole(document.body, 'button', { name: 'Open fib.scm' }),
  )
  file.click()
  await waitFor(() => {
    expect(query(document.body, '.cm-content').textContent).toContain('fib')
  })

  const view = required(
    EditorView.findFromDOM(query(document.body, '.cm-editor')),
    'an editor',
  )
  const at = SRC.indexOf('(< n 2)')
  view.dispatch({ selection: { anchor: at, head: at + '(< n 2)'.length } })
  getByRole(document.body, 'button', { name: 'Show values' }).click()

  await waitFor(() => {
    const cells = [...document.querySelectorAll('[data-panel="values"] tbody tr')]
      .map((r) => [...r.children].map((c) => c.textContent.trim()).join(' '))
    expect(cells).toEqual(['3 #f', '2 #f', '1 #t', '0 #t', '1 #t'])
  })
  expect(query(document.body, '.cm-queried').textContent).toBe('(< n 2)')

  // Recursion that branches is indented under the call it came from.
  const left = [...document.querySelectorAll('[data-panel="values"] tbody td:first-child div')]
    .map((c) => c.getBoundingClientRect().left)
  expect(left[1]).toBeGreaterThan(left[0])
  expect(left[2]).toBeGreaterThan(left[1])
  expect(left[4]).toBe(left[1])
})
