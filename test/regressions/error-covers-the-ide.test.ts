import JSZip from 'jszip'
import { flushPromises, mount } from '@vue/test-utils'
import { fireEvent, getByRole, queryByRole, queryByText } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import * as FS from '../../src/fs'
import { MockFileSystem } from '../stubs/mock-file-system'
import { installMemoryStorage, uninstallMemoryStorage } from '../stubs/memory-storage'
import { initialize } from '../../src/scamper'

// Regression for issue #890: whatever went wrong, other than a lost connection or
// an ended session, covered the whole IDE. Only a reload took that away, and it
// lost what was not saved.

vi.mock('../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))
vi.mock(
  '../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../stubs/MockCodeMirrorEditor.vue'),
)
vi.mock(
  '../../src/app/web/components/ResultsPane.vue',
  () => import('../stubs/MockResultsPane.vue'),
)
const { restart } = vi.hoisted(() => ({ restart: vi.fn() }))

// Signed in, so that the files are the server's.
vi.mock('../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: { signOut: () => Promise.resolve() },
    methods: { password: true },
    user: { id: 'u1', name: 'Ada', email: 'ada@example.edu' },
  }),
  usesServerFiles: () => true,
  restart,
}))

await initialize()

let fs: MockFileSystem
let unmount: () => void

async function mountIde() {
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await flushPromises()
}

beforeEach(async () => {
  installMemoryStorage()
  fs = new MockFileSystem()
  await fs.saveFile('lab.scm', 'lab')
  await fs.saveFile('other.scm', 'other')
  FS.setBackend(FS.localBackend(fs))
})

afterEach(() => {
  unmount()
  Connectivity.stop()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

/** @returns whether the error screen covers the IDE. */
const isCovered = () =>
  document.querySelector<HTMLElement>('.loading')?.style.display !== 'none'

const editor = () =>
  getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })

function type(text: string) {
  fireEvent.input(editor(), { target: { value: text } })
}

const open = (filename: string) => click(`Open ${filename}`)

/** Saves as autosave does. */
async function autosave() {
  window.dispatchEvent(new Event('pagehide'))
  await flushPromises()
}

const dialog = () => queryByRole(document.body, 'dialog')
const status = () => queryByText(document.body, /is not saved/)?.textContent

async function click(name: string | RegExp, role: 'button' | 'menuitem' = 'button') {
  getByRole(document.body, role, { name }).click()
  await flushPromises()
}

async function closeDialog() {
  await click('OK')
  expect(dialog()).toBeNull()
}

/** Opens lab.scm and types more than the server takes. */
async function typeTooMuch() {
  await mountIde()
  await open('lab.scm')
  const save = fs.saveFile.bind(fs)
  vi.spyOn(fs, 'saveFile').mockImplementation((filename, contents, expected) =>
    filename === 'lab.scm' && contents.length > 10
      ? Promise.reject(new Error('The file is too large for the server.'))
      : save(filename, contents, expected))
  type('far too much text')
  await autosave()
}

test('a save that is refused says why in a message one can close', async () => {
  await typeTooMuch()
  expect(isCovered()).toBe(false)
  expect(dialog()?.textContent).toContain('Could not save lab.scm')
  expect(dialog()?.textContent).toContain('The file is too large for the server.')
  await closeDialog()
  expect(editor().value).toBe('far too much text')
})

test('autosave does not say it again, but the sidebar does until a save works', async () => {
  await typeTooMuch()
  await closeDialog()
  await autosave()
  expect(dialog()).toBeNull()
  expect(status()).toContain('lab.scm is not saved')

  type('less')
  await autosave()
  expect(status()).toBeUndefined()
  expect(await fs.loadFile('lab.scm')).toBe('less')

  type('far too much again')
  await autosave()
  expect(dialog()?.textContent).toContain('Could not save lab.scm')
})

test('undoing the edits ends the problem as well', async () => {
  await typeTooMuch()
  await closeDialog()
  type('lab')
  await autosave()
  expect(status()).toBeUndefined()
})

test('opening another file says why that is not possible', async () => {
  await typeTooMuch()
  await closeDialog()
  await open('other.scm')
  expect(dialog()?.textContent).toContain('Could not save lab.scm')
  await closeDialog()
  expect(editor().value).toBe('far too much text')
})

test('so does saving by hand', async () => {
  await typeTooMuch()
  await closeDialog()
  fireEvent.keyDown(window, { key: 's', ctrlKey: true })
  await flushPromises()
  expect(dialog()?.textContent).toContain('Could not save lab.scm')
  await closeDialog()
})

test('closing the file without saving ends the problem', async () => {
  await typeTooMuch()
  await closeDialog()
  await click('File', 'menuitem')
  await click('Close File', 'menuitem')
  // Only the question, since that says that the changes could not be saved.
  await click('Close and lose changes')
  expect(dialog()).toBeNull()
  expect(status()).toBeUndefined()
})

test('a save that fails after its file was closed is nobody\'s problem', async () => {
  await mountIde()
  await open('lab.scm')
  const save = vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('500'))
  type('edited')
  await autosave()
  await closeDialog()
  await click('File', 'menuitem')
  save.mockRejectedValueOnce(new Error('500'))
  await click('Close File', 'menuitem')
  // Autosave goes on behind the question.
  let fail = () => { /* replaced below */ }
  save.mockImplementationOnce(() =>
    new Promise((_, reject) => { fail = () => { reject(new Error('500')) } }))
  await autosave()
  await click('Close and lose changes')
  fail()
  await flushPromises()
  expect(dialog()).toBeNull()
  expect(status()).toBeUndefined()
})

test('an error of another kind is not announced again', async () => {
  await typeTooMuch()
  await closeDialog()
  vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('500'))
  await autosave()
  expect(dialog()).toBeNull()
  expect(status()).toContain('lab.scm is not saved')
})

test('restoring an old version does not replace what cannot be saved', async () => {
  await mountIde()
  await open('lab.scm')
  await autosave()
  unmount()
  await typeTooMuch()
  await closeDialog()
  await click('File history')
  await click('Restore this version')
  expect(dialog()?.textContent).toContain('Could not save lab.scm')
  await closeDialog()
  expect(editor().value).toBe('far too much text')
})

test('exporting the files includes what cannot be saved', async () => {
  let zip = new Blob()
  vi.stubGlobal('URL', Object.assign(URL, {
    createObjectURL: (blob: Blob) => { zip = blob; return 'blob:zip' },
    revokeObjectURL: () => { /* nothing to free */ },
  }))
  await typeTooMuch()
  await closeDialog()
  await click(/^Export|zip/i)
  await click('Download')
  await vi.waitFor(() => { expect(zip.size).toBeGreaterThan(0) })
  const files = await JSZip.loadAsync(await zip.arrayBuffer())
  expect(await files.file('lab.scm')?.async('string')).toBe('far too much text')
})

test('signing out without saving does not ask a second time', async () => {
  await typeTooMuch()
  await closeDialog()
  await click('Sign out')
  await click('Sign out and lose changes')
  expect(restart).toHaveBeenCalled()
  const closing = new Event('beforeunload', { cancelable: true })
  window.dispatchEvent(closing)
  expect(closing.defaultPrevented).toBe(false)
  await flushPromises()
})

test('closing the tab asks first while a save is refused', async () => {
  await typeTooMuch()
  const closing = new Event('beforeunload', { cancelable: true })
  window.dispatchEvent(closing)
  expect(closing.defaultPrevented).toBe(true)
  await flushPromises()
})

test('a file that cannot be deleted leaves the IDE usable', async () => {
  await mountIde()
  await open('lab.scm')
  vi.spyOn(fs, 'deleteFile').mockRejectedValueOnce(new Error('500'))
  // It may be gone already, which the drawer should show then.
  const list = vi.spyOn(fs, 'getFileList')
  await click('Actions for other.scm')
  await click(/^Delete/, 'menuitem')
  await click('Delete')
  expect(isCovered()).toBe(false)
  expect(dialog()?.textContent).toContain('Could not delete other.scm')
  expect(list).toHaveBeenCalled()
  await closeDialog()
})

test('a file that cannot be read says so when it is duplicated', async () => {
  await mountIde()
  vi.spyOn(fs, 'loadFile').mockRejectedValue(new Error('500'))
  await click('Actions for other.scm')
  await click(/^Duplicate/, 'menuitem')
  await click('OK')
  expect(dialog()?.textContent).toContain('Could not copy other.scm')
  await closeDialog()
})

test('a history that cannot be listed says so', async () => {
  await mountIde()
  vi.spyOn(FS.getHistory(), 'list').mockRejectedValueOnce(new Error('500'))
  await click('File history')
  expect(dialog()?.textContent).toContain('Could not open the file history')
  await closeDialog()
})

test('a file that cannot be opened leaves the open one', async () => {
  await mountIde()
  await open('lab.scm')
  vi.spyOn(fs, 'loadFile').mockRejectedValueOnce(new Error('500'))
  await open('other.scm')
  expect(isCovered()).toBe(false)
  expect(dialog()?.textContent).toContain('Could not open other.scm')
  await closeDialog()
  expect(editor().value).toBe('lab')
})

// Without a listing there is nothing to work with.
test('files that cannot be listed at the start still take the whole screen', async () => {
  vi.spyOn(fs, 'getFileList').mockRejectedValue(new Error('500'))
  await mountIde()
  expect(isCovered()).toBe(true)
  expect(document.body.textContent).toContain('Could not list your files: 500')
})
