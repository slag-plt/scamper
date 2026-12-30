import { flushPromises, mount } from '@vue/test-utils'
import { fireEvent, findByRole, getByRole } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { ScamperLanguageServer } from '../../../src/app/web/codemirror/lsp/server'
import { openFolders, setFoldersOpen } from '../../../src/app/web/project-prefs'
import { setCheckExamples } from '../../../src/app/web/run-prefs'
import { mkLoc, mkRange } from '../../../src/lpm'
import Scamper, { initialize } from '../../../src/scamper'
import { mockEditorHandle } from '../../stubs/mock-editor-handle'
import { MockFileSystem } from '../../stubs/mock-file-system'

vi.mock('../../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))

vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)

vi.mock(
  '../../../src/app/web/components/ResultsPane.vue',
  () => import('../../stubs/MockResultsPane.vue'),
)

await initialize()

// #570: a folder is a part of the names of its files, so a name that a student
// types may not have a slash in it.

const PROGRAM = `;;; (add1 n) -> number?
;;;   n : number?
;;; Adds one.
;;; @example (add1 1) -> 2
(define add1 (lambda (n) (+ n 1)))`

let fs: MockFileSystem
let unmount: () => void

beforeEach(async () => {
  fs = new MockFileSystem()
  FS.setBackend(FS.localBackend(fs))
  await fs.saveFile('labs/lab1.scm', PROGRAM)
  await fs.saveFile('notes.txt', 'notes')
  setFoldersOpen(['labs'], true)
  mockEditorHandle.cursorPath = ['define']
  const wrapper = mount(IdeApp, { attachTo: document.body })
  unmount = () => { wrapper.unmount() }
  await findByRole(document.body, 'button', { name: 'Create file' })
  await flushPromises()
})

afterEach(() => {
  unmount()
  setFoldersOpen([...openFolders.value], false)
  mockEditorHandle.cursorPath = []
  vi.restoreAllMocks()
  document.body.innerHTML = ''
})

async function click(role: 'button' | 'menuitem', name: string | RegExp) {
  getByRole(document.body, role, { name }).click()
  await flushPromises()
}

async function pick(filename: string, action: RegExp) {
  await click('button', `Actions for ${filename}`)
  await click('menuitem', action)
}

/** Answers the prompt on screen with `name`. @returns the name that it suggested */
async function enterName(name: string): Promise<string> {
  const prompt = getByRole(document.body, 'dialog', { name: /file/i })
  const field = getByRole<HTMLInputElement>(prompt, 'textbox')
  const suggested = field.value
  fireEvent.input(field, { target: { value: name } })
  getByRole(prompt, 'button', { name: 'OK' }).click()
  await flushPromises()
  return suggested
}

const names = async () => (await fs.getFileList()).map((f) => f.name).sort()

const naming: [string, () => Promise<void>][] = [
  ['a new file', () => click('button', 'Create file')],
  ['a renamed file', () => pick('notes.txt', /^Rename/)],
  ['a copy', () => pick('notes.txt', /^Duplicate/)],
]

test.each(naming)('%s cannot have a slash in its name', async (_, ask) => {
  await ask()
  await enterName('labs/lab2.scm')
  expect(document.body.textContent).toContain('A file name cannot have a slash (/) in it.')
  expect(await names()).toEqual(['labs/lab1.scm', 'notes.txt'])
})

test('a file cannot have the name of a folder', async () => {
  await fs.saveFile('v1.0/a.scm', '')
  await pick('notes.txt', /^Rename/)
  await enterName('v1.0')
  expect(document.body.textContent).toContain('Folder v1.0 already exists!')
  await click('button', 'OK')

  fireEvent.drop(getByRole(document.body, 'button', { name: 'Open notes.txt' }), {
    dataTransfer: { types: ['Files'], files: [new File(['uploaded'], 'labs')] },
  })
  await flushPromises()
  expect(document.body.textContent).toContain('Folder labs already exists!')
  expect(await names()).toEqual(['labs/lab1.scm', 'notes.txt', 'v1.0/a.scm'])
})

test('a renamed file and a copy stay in the folder', async () => {
  await click('button', 'Open labs/lab1.scm')
  await pick('labs/lab1.scm', /^Rename/)
  expect(await enterName('lab2.scm')).toBe('lab1.scm')
  await pick('labs/lab2.scm', /^Duplicate/)
  expect(await enterName('lab3.scm')).toBe('lab2-copy.scm')
  expect(await names()).toEqual(expect.arrayContaining(['labs/lab2.scm', 'labs/lab3.scm', 'notes.txt']))
  expect(await names()).not.toContain('labs/lab1.scm')
})

test('a download has the name of the file, without the folder', async () => {
  let name = ''
  vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(
    function (this: HTMLAnchorElement) { name = this.download })
  await pick('labs/lab1.scm', /^Download/)
  expect(name).toBe('lab1.scm')
})

// Each of these compiles and runs the program on its own.
test('everything that runs a file does so in its folder', async () => {
  const scamper = Scamper.getInstance()
  const execute = vi.spyOn(scamper, 'execute')
  const trace = vi.spyOn(scamper, 'traceStatement')
  const aside = vi.spyOn(scamper, 'runAside')
  const repl = vi.spyOn(scamper, 'startRepl')
  const setFolder = vi.spyOn(ScamperLanguageServer.prototype, 'setFolder')
  await click('button', 'Open labs/lab1.scm')
  await click('button', /^(Run|Autorun)$/)
  expect(execute.mock.lastCall?.[0].folder).toBe('labs')
  await vi.waitFor(() => { expect(aside.mock.lastCall?.[2]).toBe('labs') })

  aside.mockClear()
  setCheckExamples(false)
  await flushPromises()
  setCheckExamples(true)
  await vi.waitFor(() => { expect(aside.mock.lastCall?.[2]).toBe('labs') })

  aside.mockClear()
  const at = PROGRAM.lastIndexOf('(+ n 1)')
  mockEditorHandle.highlighted = mkRange(mkLoc(5, 1, at), mkLoc(5, 7, at + 6))
  await click('button', 'Show values')
  await vi.waitFor(() => { expect(aside.mock.lastCall?.[2]).toBe('labs') })

  await click('button', 'Step statement')
  expect(trace.mock.lastCall?.[0].folder).toBe('labs')

  await click('button', 'Open a REPL')
  expect(repl.mock.lastCall?.[0].folder).toBe('labs')
  await vi.waitFor(() => {
    expect(setFolder).toHaveBeenLastCalledWith('inmemory://repl-prompt.scm', 'labs')
  })
})
