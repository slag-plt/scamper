import { flushPromises, mount } from '@vue/test-utils'
import {
  findByRole,
  fireEvent,
  getAllByRole,
  getByRole,
  queryByRole,
  waitFor,
} from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { mkLoc, mkRange } from '../../../src/lpm'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { mockEditorHandle } from '../../stubs/mock-editor-handle'
import { initialize } from '../../../src/scamper'
import '../../../src/app/web/renderers'
import { setLiveEvaluation } from '../../../src/app/web/run-prefs'

vi.mock('../../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))

vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)

await initialize()

const FACTORIAL = `;;; (factorial n) -> number?
;;;   n : number?
;;; Computes n!
;;; @example (factorial 3) -> 6
;;; @example (factorial 1) -> 1
(define factorial
  (lambda (n)
    (if (zero? n) 1 (* n (factorial (- n 1))))))`

// The Values panel (#373): highlight an expression, ask, and see one row for
// each time it was evaluated.
describe('IDE Values panel', () => {
  let fs: MockFileSystem
  let unmount: () => void

  beforeEach(() => {
    localStorage.clear()
    fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
  })

  afterEach(() => {
    unmount()
    setLiveEvaluation(true)
    vi.restoreAllMocks()
    document.body.innerHTML = ''
  })

  async function mountIde(src = FACTORIAL) {
    await fs.saveFile('a.scm', src)
    await fs.saveFile('b.scm', '(+ 1 2)')
    const wrapper = mount(IdeApp, { attachTo: document.body })
    unmount = () => { wrapper.unmount() }
    await findByRole(document.body, 'button', { name: 'Create file' })
    await flushPromises()
    await open('a.scm')
  }

  async function open(filename: string) {
    getByRole(document.body, 'button', { name: `Open ${filename}` }).click()
    await flushPromises()
  }

  /** Highlights `text` in `src` and asks for its values. */
  async function showValues(text: string, src = FACTORIAL) {
    const at = src.lastIndexOf(text)
    mockEditorHandle.highlighted = mkRange(
      mkLoc(1, 1, at),
      mkLoc(1, 1, at + text.length - 1),
    )
    getByRole(document.body, 'button', { name: 'Show values' }).click()
    await flushPromises()
    await waitFor(() => {
      expect(panel().textContent).not.toContain('Running')
    })
  }

  const found = () =>
    document.querySelector<HTMLElement>('[data-panel="values"]')

  function panel(): HTMLElement {
    const el = found()
    if (el === null) throw new Error('the Values panel is not open')
    return el
  }

  /** The table, a string per line. */
  const table = () =>
    getAllByRole(panel(), 'row').map((r) =>
      [...r.children].map((c) => c.textContent.trim()).join(' | '),
    )

  const said = () =>
    getAllByRole(panel(), 'status')
      .map((s) => s.textContent.trim())
      .filter((s) => s !== '')

  async function edit(src: string) {
    const box = getByRole<HTMLTextAreaElement>(document.body, 'textbox', {
      name: 'Source code',
    })
    box.value = src
    box.dispatchEvent(new Event('input'))
    await flushPromises()
  }

  test('shows values as the renderers of the program do (#779)', async () => {
    const src = `(import renderer)
(struct coin (cents))
;;; (twice c) -> coin?
;;;   c : coin?
;;; Doubles c.
;;; @example (twice (coin 5)) -> (coin 10)
(define twice (lambda (c) (coin (* 2 (coin-cents c)))))
(set-renderer! coin? (lambda (c) (string-append (number->string (coin-cents c)) "c")))`
    await mountIde(src)
    await showValues('(coin (* 2 (coin-cents c)))', src)
    expect(table()).toEqual(['c | value', '5c | 10c'])
  })

  test('shows a row for every call, and underlines the expression', async () => {
    await mountIde()
    expect(found()).toBeNull()
    await showValues('(factorial (- n 1))')
    expect(table()).toEqual(['n | value', '3 | 2', '2 | 1', '1 | 1'])
    expect(said()).toEqual([])
    const at = FACTORIAL.lastIndexOf('(factorial (- n 1))')
    expect(mockEditorHandle.queried?.begin.idx).toBe(at)
  })

  test('is a tab beside the output, and goes back to it when closed', async () => {
    await mountIde()
    await showValues('(zero? n)')
    const tab = getByRole(document.body, 'tab', { name: 'Values' })
    expect(tab.getAttribute('aria-selected')).toBe('true')
    expect(getByRole(document.body, 'tab', { name: 'Output' })).toBeTruthy()

    getByRole(document.body, 'button', { name: 'Close Values' }).click()
    await flushPromises()
    expect(found()).toBeNull()
    expect(mockEditorHandle.queried).toBeNull()
  })

  test('switches between the examples', async () => {
    await mountIde()
    await showValues('(zero? n)')
    const choice = getByRole(panel(), 'combobox', { name: 'Example:' })
    fireEvent.change(choice, { target: { value: '1' } })
    await waitFor(() => {
      expect(table()).toEqual(['n | value', '1 | #f', '0 | #t'])
    })
  })

  test('an edit marks the values out of sync, and asking again does not touch the output', async () => {
    setLiveEvaluation(false)
    await mountIde()
    await showValues('(zero? n)')
    await edit(`${FACTORIAL}\n`)
    expect(said()).toContain('(Out of sync with the code)')
    expect(table()).toHaveLength(5)
    expect(mockEditorHandle.queried).toBeNull()

    await showValues('(zero? n)')
    expect(said()).toEqual([])
    const output = document.querySelector('[data-panel="output"]')
    expect(output?.textContent).toContain('Your code has changed since this run')
  })

  test('closes when another file is opened', async () => {
    await mountIde()
    await showValues('(zero? n)')
    await open('b.scm')
    expect(found()).toBeNull()
  })

  test('says so when there is no example', async () => {
    const src = '(define f (lambda (x) (* x x)))'
    await mountIde(src)
    await showValues('(* x x)', src)
    expect(said()).toEqual([
      'f needs an @example in its comment, so that there is a call to show values from.',
    ])
    expect(queryByRole(panel(), 'table')).toBeNull()
  })

  const f = (body: string) => `;;; (f n) -> any
;;;   n : number?
;;; Does something.
;;; @example (f 1) -> 0
(define f (lambda (n) ${body}))`

  test('says so when the expression was never reached', async () => {
    const src = f('(if (= n 1) "one" "other")')
    await mountIde(src)
    await showValues('"other"', src)
    expect(said()).toEqual([
      '(f 1) finished without ever reaching this expression.',
    ])
  })

  test('says so when the run hit an error', async () => {
    const src = f('(+ n (car null))')
    await mountIde(src)
    await showValues('(car null)', src)
    expect(table()).toEqual(['n | value', '1 | never finished'])
    expect(said().join()).toContain('The run stopped with an error: car: expected pair')
  })

  test('says so when there were too many values', async () => {
    const src = f('(f (+ n 1))')
    await mountIde(src)
    await showValues('(+ n 1)', src)
    expect(table()).toHaveLength(51)
    const text = said().join()
    expect(text).toContain('These are the first 50 of 1000 values.')
    expect(text).toContain('(f 1) was stopped after 1000 values.')
  })
})
