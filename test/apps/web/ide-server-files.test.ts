import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { liveEvaluation } from '../../../src/app/web/run-prefs'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import { SCRATCH } from '../../stubs/file-server'
import { LiveServer } from '../../stubs/live-server'
import { mockEditorHandle } from '../../stubs/mock-editor-handle'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

// The IDE with the files of a signed-in student, and the server's own code at the
// other end: where that edits files live (#902), and where it takes them as wholes.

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
const { restart } = vi.hoisted(() => ({ restart: vi.fn() }))
vi.mock('../../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: { signOut: () => Promise.resolve() },
    methods: { password: true },
    user: { id: 'u1', name: 'Ada', email: 'ada@example.edu' },
  }),
  usesServerFiles: () => true,
  restart,
}))

await initialize()

let server: LiveServer
let unmount: () => void

/** Opens the IDE on two files and `others`. */
async function start(isLive: boolean, others: Record<string, Uint8Array> = {}) {
  installMemoryStorage()
  server = await LiveServer.start(isLive)
  for (const [name, bytes] of Object.entries(others)) await server.put(name, bytes)
  await server.put('lab.scm', '(+ 1 2)')
  await server.put('other.scm', '"other"')
  FS.setBackend(FS.serverBackend(server.url))
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await findByRole(document.body, 'button', { name: 'Create file' })
  await open('lab.scm', '(+ 1 2)')
}

afterEach(async () => {
  unmount()
  Connectivity.stop()
  liveEvaluation.value = false
  await server.stop()
  restart.mockClear()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

const editor = () =>
  getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })

function type(text: string) {
  fireEvent.input(editor(), { target: { value: text } })
}

const shows = (text: string) =>
  vi.waitFor(() => { expect(editor().value).toBe(text) }, { timeout: 5000 })

const saveState = () => document.querySelector('.save-state')?.textContent.trim()

async function open(filename: string, expected: string) {
  (await findByRole(document.body, 'button', { name: `Open ${filename}` })).click()
  await shows(expected)
  // Until then, the IDE does not take another file.
  await vi.waitFor(() => {
    expect(document.querySelector(`[data-file="${filename}"] .selected`)).not.toBeNull()
  })
}

async function pick(menu: string, item: RegExp | string) {
  getByRole(document.body, 'button', { name: menu }).click()
  await flushPromises()
  getByRole(document.body, 'menuitem', { name: item }).click()
  await flushPromises()
}

/** Answers a dialog called `title`, once it is there. */
async function answer(title: string, button: string) {
  const dialog = await findByRole(document.body, 'dialog', { name: title })
  getByRole(dialog, 'button', { name: button }).click()
  await flushPromises()
}

const isStored = (files: Record<string, string>) =>
  vi.waitFor(async () => { expect(await server.files()).toMatchObject(files) },
    { timeout: 5000 })

const versionsOf = async (name: string) => {
  const { history } = server.stores
  const { snapshots } = await history.index(SCRATCH, name)
  return Promise.all(snapshots.map(({ id }) => history.read(SCRATCH, name, id)))
}

const fileNamed = (name: string) => ({ projectId: SCRATCH, name })

// What was fixed for files that are saved as wholes, which must not come back.
describe.each([['live', true], ['as wholes', false]])('files saved %s', (_, isLive) => {
  beforeEach(() => start(isLive))

  test('an edit is saved with Ctrl+S, with a version, and the header says so', async () => {
    expect(saveState()).toBe('Saved')
    type('(+ 1 3)')
    await flushPromises()
    expect(saveState()).toBe('Saving…')
    fireEvent.keyDown(window, { key: 's', ctrlKey: true })
    await vi.waitFor(() => { expect(saveState()).toBe('Saved') })
    expect(await server.files()).toMatchObject({ 'lab.scm': '(+ 1 3)' })
    expect(await versionsOf('lab.scm')).toContain('(+ 1 3)')
  })

  test('saving while more is typed is not a problem to be told of', async () => {
    const real = fetch
    const { documentStore } = server.stores
    const save = documentStore.save.bind(documentStore)
    const wait = () => new Promise((resolve) => setTimeout(resolve, 30))
    vi.stubGlobal('fetch', (...args: Parameters<typeof fetch>) => wait().then(() => real(...args)))
    documentStore.save = (...args) => wait().then(() => save(...args))

    fireEvent.keyDown(window, { key: 's', ctrlKey: true })
    for (let i = 0; i < 50; i++) {
      type(`(+ 1 ${i})`)
      await new Promise((resolve) => setTimeout(resolve, 10))
    }
    expect(queryByRole(document.body, 'dialog')).toBeNull()
    await isStored({ 'lab.scm': '(+ 1 49)' })
  })

  test('an edit made just before opening another file is saved (#238)', async () => {
    type('(+ 1 3)')
    await open('other.scm', '"other"')
    expect(await server.files()).toMatchObject({ 'lab.scm': '(+ 1 3)' })
    await open('lab.scm', '(+ 1 3)')
  })

  test('a program reads what is in the editor, and writes to it (#832)', async () => {
    type('(+ 1 3)')
    expect(await FS.getFS().loadFile('lab.scm')).toBe('(+ 1 3)')
    await FS.getFS().saveFile('lab.scm', 'written')
    expect(editor().value).toBe('written')
    expect(await server.files()).toMatchObject({ 'lab.scm': 'written' })
  })

  test('renaming keeps the edits, and the editor on the file', async () => {
    type('(+ 1 3)')
    await pick('Actions for lab.scm', /Rename/)
    const dialog = getByRole(document.body, 'dialog', { name: 'Rename file' })
    fireEvent.input(getByRole(dialog, 'textbox'), { target: { value: 'hw.scm' } })
    await answer('Rename file', 'OK')
    await isStored({ 'hw.scm': '(+ 1 3)' })
    await findByRole(document.body, 'button', { name: 'Open hw.scm' })
    await shows('(+ 1 3)')
    type('(+ 1 4)')
    await isStored({ 'hw.scm': '(+ 1 4)' })
    expect(Object.keys(await server.files())).toEqual(['hw.scm', 'other.scm'])
  })

  test('deleting closes it, and says no more about it', async () => {
    type('(+ 1 3)')
    await pick('Actions for lab.scm', 'Delete')
    await answer('Delete file', 'Delete')
    await vi.waitFor(() => { expect(editor().value).not.toBe('(+ 1 3)') })
    await new Promise((resolve) => setTimeout(resolve, 100))
    expect(queryByRole(document.body, 'dialog')).toBeNull()
    expect(await server.files()).toEqual({ 'other.scm': '"other"' })
    expect(await versionsOf('lab.scm')).toContain('(+ 1 3)')
  })

  test('uploading over it shows the new one', async () => {
    type('(+ 1 3)')
    fireEvent.drop(getByRole(document.body, 'button', { name: 'Open lab.scm' }), {
      dataTransfer: { types: ['Files'], files: [new File(['new'], 'lab.scm')] },
    })
    await answer('Overwrite file', 'Overwrite')
    await shows('new')
    expect(await server.files()).toMatchObject({ 'lab.scm': 'new' })
    type('newer')
    await isStored({ 'lab.scm': 'newer' })
  })

  test('restoring a version keeps the one that it replaces (#42)', async () => {
    fireEvent.keyDown(window, { key: 's', ctrlKey: true })
    await vi.waitFor(async () => { expect(await versionsOf('lab.scm')).toHaveLength(1) })
    type('(+ 1 3)')
    getByRole(document.body, 'button', { name: 'File history' }).click()
    const dialog = await findByRole(document.body, 'dialog')
    const oldest = await vi.waitFor(() => {
      const [last] = [...dialog.querySelectorAll<HTMLElement>('[role="option"]')].slice(-1)
      expect(last).toBeDefined()
      return last
    })
    oldest.click()
    await flushPromises()
    getByRole(dialog, 'button', { name: 'Restore this version' }).click()
    await shows('(+ 1 2)')
    await isStored({ 'lab.scm': '(+ 1 2)' })
    expect(await versionsOf('lab.scm')).toContain('(+ 1 3)')
  })
})

describe('a file that is edited live', () => {
  beforeEach(() => start(true))

  /** The control's look says whether it is about to run the program by itself. */
  const isAboutToRun = () => document.querySelector('.run-group--pending') !== null

  test('shows what is typed elsewhere, without running the program', async () => {
    liveEvaluation.value = true
    await server.put('lab.scm', '(+ 1 3)')
    await shows('(+ 1 3)')
    await flushPromises()
    expect(isAboutToRun()).toBe(false)
    expect(saveState()).toBe('Saved')
    type('(+ 1 4)')
    await flushPromises()
    expect(isAboutToRun()).toBe(true)
  })

  test('is closed, with a message, once it is deleted elsewhere', async () => {
    await server.stores.documents.remove(fileNamed('lab.scm'), new Date())
    await answer('lab.scm was deleted', 'OK')
    expect(queryByRole(document.body, 'button', { name: 'Open lab.scm' })).toBeNull()
    expect(saveState()).toBeUndefined()
  })

  test('has its new name once it is renamed elsewhere', async () => {
    await server.stores.documents.rename(fileNamed('lab.scm'), 'hw.scm')
    await findByRole(document.body, 'button', { name: 'Open hw.scm' })
    type('(+ 1 3)')
    await isStored({ 'hw.scm': '(+ 1 3)' })
  })

  test('is edited as the kind of file that it is renamed to elsewhere', async () => {
    const isProgram = () => mockEditorHandle.adapter?.status().isScamper
    expect(isProgram()).toBe(true)
    await server.stores.documents.rename(fileNamed('lab.scm'), 'lab.txt')
    await vi.waitFor(() => { expect(isProgram()).toBe(false) })
    await shows('(+ 1 2)')
  })

  test('is the copy that was made of it, if another took its place under edits', async () => {
    await server.stop()
    type('mine')
    await server.stores.documents.remove(fileNamed('lab.scm'), new Date())
    await server.put('lab.scm', 'other')
    await server.start()
    const copy = 'lab (from this browser).scm'
    await vi.waitFor(() => {
      expect(document.querySelector(`[data-file="${copy}"] .selected`)).not.toBeNull()
    }, { timeout: 10_000 })
    await answer('Changed in two places', 'OK')
    await shows('mine')
    type('mine, too')
    await isStored({ 'lab.scm': 'other', [copy]: 'mine, too' })
  }, 15_000)

  test('is saved as a whole once the server no longer edits files live', async () => {
    type('(+ 1 3)')
    await server.switchOff()
    type('(+ 1 4)')
    await vi.waitFor(() => { expect(saveState()).not.toBe('Not saved yet') },
      { timeout: 10_000 })
    await shows('(+ 1 4)')
    fireEvent.keyDown(window, { key: 's', ctrlKey: true })
    await isStored({ 'lab.scm': '(+ 1 4)' })
    expect(Object.keys(await server.files())).toEqual(['lab.scm', 'other.scm'])
  }, 15_000)

  test('is not left without asking while it cannot be saved (#886)', async () => {
    await server.stop()
    type('(+ 1 3)')
    await vi.waitFor(() => { expect(saveState()).toBe('Not saved yet') })

    fireEvent.keyDown(window, { key: 's', ctrlKey: true })
    await answer('Could not save lab.scm', 'OK')
    getByRole(document.body, 'button', { name: 'Open other.scm' }).click()
    await answer('Could not save lab.scm', 'OK')
    getByRole(document.body, 'button', { name: 'Sign out' }).click()
    await answer('Sign out without saving?', 'Cancel')
    expect(restart).not.toHaveBeenCalled()
    const closing = new Event('beforeunload', { cancelable: true })
    window.dispatchEvent(closing)
    expect(closing.defaultPrevented).toBe(true)
    expect(editor().value).toBe('(+ 1 3)')

    await server.start()
    await vi.waitFor(() => { expect(saveState()).toBe('Saved') }, { timeout: 10_000 })
    expect(await server.files()).toMatchObject({ 'lab.scm': '(+ 1 3)' })
  }, 15_000)

  test('is not left without a word if the server does not answer', async () => {
    vi.spyOn(WebSocket.prototype, 'send').mockReturnValue()
    type('(+ 1 3)')
    getByRole(document.body, 'button', { name: 'Open other.scm' }).click()
    await vi.waitFor(() => answer('Could not save lab.scm', 'OK'), { timeout: 10_000 })
    expect(editor().value).toBe('(+ 1 3)')
  }, 15_000)

  test('says why it cannot be stored, once, and when that is over', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    const saving = vi.spyOn(server.stores.documentStore, 'save')
      .mockRejectedValue(new Error('away'))
    type('(+ 1 3)')
    await answer('Could not save lab.scm', 'OK')
    expect(document.body.textContent).toContain('lab.scm is not saved')
    expect(saveState()).toBe('Not saved yet')
    await new Promise((resolve) => setTimeout(resolve, 200))
    expect(queryByRole(document.body, 'dialog')).toBeNull()

    saving.mockRestore()
    await vi.waitFor(() => { expect(saveState()).toBe('Saved') })
    expect(document.body.textContent).not.toContain('lab.scm is not saved')
  })

  test('asks to sign in once the session has ended', async () => {
    server.user = 'signedOut'
    const dialog = await findByRole(document.body, 'dialog', { name: /Sign in/ })
    expect(dialog.textContent).toContain('Your session ended')
  })
})

test('the header says that a file saved as a whole is not, once offline', async () => {
  await start(false)
  type('(+ 1 3)')
  await flushPromises()
  expect(saveState()).toBe('Saving…')
  Connectivity.reportUnreachable()
  await flushPromises()
  expect(saveState()).toBe('Not saved yet')
})

test('a file that cannot be edited is shown, with an offer to download it', async () => {
  const bytes = new Uint8Array([0x61, 0xff])
  await start(true, { 'odd.txt': bytes })
  const blobs: Blob[] = []
  vi.stubGlobal('URL', Object.assign(URL, {
    createObjectURL: (blob: Blob) => { blobs.push(blob); return 'blob:x' },
    revokeObjectURL: () => undefined,
  }))
  vi.spyOn(HTMLAnchorElement.prototype, 'click').mockReturnValue()
  await open('odd.txt', 'a\uFFFD')
  await answer('odd.txt cannot be edited here', 'Download')
  await vi.waitFor(() => { expect(blobs).toHaveLength(1) })
  expect(new Uint8Array(await blobs[0].arrayBuffer())).toEqual(bytes)
  expect(document.body.textContent).toContain('Read-only')
})

/** Opens the history of `filename` on its oldest version, and @returns the dialog. */
async function openHistory(filename: string) {
  getByRole(document.body, 'button', { name: 'File history' }).click()
  const dialog = await findByRole(document.body, 'dialog', { name: 'File history' })
  chooseFile(dialog, filename)
  await flushPromises()
  const versions = [...dialog.querySelectorAll<HTMLElement>('[role="option"]')]
  versions[versions.length - 1].click()
  await flushPromises()
  return dialog
}

function chooseFile(history: HTMLElement, filename: string) {
  fireEvent.change(getByRole<HTMLSelectElement>(history, 'combobox'), {
    target: { value: filename },
  })
}

test('restoring over a file that is only shown asks first, and makes it editable', async () => {
  await start(true, { 'odd.txt': new Uint8Array([0x61, 0xff]) })
  await server.stores.history.record(USER, 'odd.txt', 'older', new Date(), true)
  await open('odd.txt', 'a\uFFFD')
  await answer('odd.txt cannot be edited here', 'Close')

  for (const [button, stored] of [['Cancel', 'a\uFFFD'], ['Restore', 'older']]) {
    const dialog = await openHistory('odd.txt')
    getByRole(dialog, 'button', { name: 'Restore this version' }).click()
    await answer('Restore without keeping the current version?', button)
    await isStored({ 'odd.txt': stored })
    await shows(stored)
  }
  type('newer')
  await open('other.scm', '"other"')
  await isStored({ 'odd.txt': 'newer' })
})

test('a version is restored into the open file after that was deleted elsewhere', async () => {
  await start(false)
  await server.stores.history.record(USER, 'lab.scm', 'older', new Date(), true)
  await server.stores.documents.remove({ projectId: USER, name: 'lab.scm' }, new Date())
  const history = await openHistory('lab.scm')
  getByRole(history, 'button', { name: /this version/ }).click()
  await shows('older')
  await isStored({ 'lab.scm': 'older' })
})

test('the history says that it cannot be read, also once told of being offline', async () => {
  await start(true)
  await server.stores.history.record(USER, 'other.scm', 'older', new Date(), true)
  getByRole(document.body, 'button', { name: 'File history' }).click()
  const history = await findByRole(document.body, 'dialog', { name: 'File history' })
  await flushPromises()
  vi.stubGlobal('fetch', () => Promise.reject(new TypeError('Failed to fetch')))
  getByRole(document.body, 'button', { name: 'Open other.scm' }).click()
  await answer('Scamper is offline', 'OK')
  expect(queryByRole(document.body, 'dialog', { name: 'File history' })).toBe(history)

  chooseFile(history, 'other.scm')
  await answer('Scamper is offline', 'OK')
  expect(queryByRole(document.body, 'dialog')).toBeNull()
})
