import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import { SCRATCH, SCRATCH_PROJECT } from '../stubs/file-server'
import { LiveServer } from '../stubs/live-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../stubs/memory-storage'

// Regression for issue #886: Scamper let go of the open file whether or not its
// last save went through, and the edits that were not saved yet went with it.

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

let server: LiveServer
let unmount: () => void

// Every test starts with an edit in lab.scm that is not saved yet.
beforeEach(async () => {
  installMemoryStorage()
  server = await LiveServer.start()
  await server.put('lab.scm', 'lab')
  await server.put('other.scm', 'other')
  await server.put('picture.png', new Uint8Array([1]))
  FS.setBackend(FS.serverBackend(server.url, SCRATCH_PROJECT))
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await findByRole(document.body, 'button', { name: 'Create file' })
  await flushPromises()
  await open('lab.scm')
  await shows('lab')
  type('lab, edited')
})

afterEach(async () => {
  unmount()
  Connectivity.stop()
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

const isStored = (files: Record<string, string>) =>
  vi.waitFor(async () => { expect(await server.files()).toMatchObject(files) },
    { timeout: 5000 })

async function open(filename: string) {
  getByRole(document.body, 'button', { name: `Open ${filename}` }).click()
  await flushPromises()
}

async function closeFile() {
  getByRole(document.body, 'menuitem', { name: 'File' }).click()
  await flushPromises()
  getByRole(document.body, 'menuitem', { name: 'Close File' }).click()
  await flushPromises()
}

function upload(filename: string, text: string) {
  const drawer = getByRole(document.body, 'button', { name: 'Open lab.scm' })
  fireEvent.drop(drawer, {
    dataTransfer: { types: ['Files'], files: [new File([text], filename)] },
  })
}

/** Answers the dialog on screen, which has to be called `title`. */
async function answer(title: string, button: string) {
  const dialog = await findByRole(document.body, 'dialog', { name: title }, { timeout: 7000 })
  const text = dialog.textContent
  getByRole(dialog, 'button', { name: button }).click()
  await flushPromises()
  return text
}

/** Saves as the IDE does when the student switches to another tab. */
async function hideTab() {
  window.dispatchEvent(new Event('pagehide'))
  await flushPromises()
}

/** @returns what brings the network back, of which only a heartbeat tells the page */
async function goOffline() {
  const plugIn = await server.unplug()
  return async () => {
    await plugIn()
    Connectivity.start(server.url)
    expect(await Connectivity.checkNow()).toBe('online')
  }
}

async function signOut() {
  getByRole(document.body, 'button', { name: 'Sign out' }).click()
  await flushPromises()
}

/** Has the server not store what is typed, although it can still be reached. */
function refuseEdits() {
  vi.spyOn(console, 'error').mockReturnValue()
  return vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('away'))
}

describe('opening another file', () => {
  test('when the connection has just dropped keeps the open one, and saves it later', async () => {
    const goOnline = await goOffline()
    await open('other.scm')
    await answer('Could not save lab.scm', 'OK')
    expect(editor().value).toBe('lab, edited')

    await goOnline()
    await isStored({ 'lab.scm': 'lab, edited' })
    type('lab, edited more')
    await isStored({ 'lab.scm': 'lab, edited more' })
  })

  test.each(['other.scm', 'picture.png'])(
    'keeps the open one if just its save fails: %s', async (filename) => {
      const refusal = refuseEdits()
      await open(filename)
      await answer('Could not save lab.scm', 'OK')
      expect(editor().value).toBe('lab, edited')
      refusal.mockRestore()
      await isStored({ 'lab.scm': 'lab, edited' })
    })

  // Something else can have made it a moment before, such as New File.
  test('shows the files as they are now, even if it fails', async () => {
    refuseEdits()
    await server.stores.files.write(SCRATCH, 'made just now.scm', new Uint8Array())
    await open('other.scm')
    await answer('Could not save lab.scm', 'OK')
    await findByRole(document.body, 'button', { name: 'Open made just now.scm' })
  })

  test('keeps the open one if just the other one cannot be loaded', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await vi.waitFor(async () => {
      expect(await server.files()).toMatchObject({ 'lab.scm': 'lab, edited' })
    })
    vi.spyOn(server.stores.documentStore, 'read').mockRejectedValueOnce(new Error('away'))
    await open('other.scm')
    await answer('Could not open other.scm', 'OK')
    expect(editor().value).toBe('lab, edited')
    type('lab, edited more')
    await isStored({ 'lab.scm': 'lab, edited more' })
  })
})

describe('File > Close File', () => {
  const question = 'Close without saving?'

  test('while offline asks before losing the edits', async () => {
    const goOnline = await goOffline()
    Connectivity.reportUnreachable()
    await closeFile()
    await answer(question, 'Cancel')
    expect(editor().value).toBe('lab, edited')

    await closeFile()
    await answer(question, 'Close and lose changes')
    expect(editor().value).not.toBe('lab, edited')
    await goOnline()
    await new Promise((resolve) => setTimeout(resolve, 200))
    expect(await server.files()).toMatchObject({ 'lab.scm': 'lab' })
  })

  test('while offline just closes a file that is saved', async () => {
    await isStored({ 'lab.scm': 'lab, edited' })
    await vi.waitFor(() => {
      expect(document.querySelector('.save-state')?.textContent.trim()).toBe('Saved')
    })
    await goOffline()
    Connectivity.reportUnreachable()
    await closeFile()
    expect(queryByRole(document.body, 'dialog', { name: question })).toBeNull()
    expect(editor().value).not.toBe('lab, edited')
  })

  test('saves what was typed while a save was running', async () => {
    const { documentStore } = server.stores
    const save = documentStore.save.bind(documentStore)
    vi.spyOn(documentStore, 'save').mockImplementationOnce(async (...args) => {
      await new Promise((resolve) => setTimeout(resolve, 100))
      return save(...args)
    })
    await hideTab()
    type('lab, edited twice')
    await closeFile()
    await vi.waitFor(() => { expect(editor().value).not.toBe('lab, edited twice') })
    expect(await server.files()).toMatchObject({ 'lab.scm': 'lab, edited twice' })
  })
})

describe('other ways to leave a file', () => {
  test('declining to overwrite a file leaves the open one saving', async () => {
    await open('other.scm')
    await shows('other')
    upload('lab.scm', 'new')
    await answer('Overwrite file', 'Cancel')
    type('other, edited')
    await isStored({ 'lab.scm': 'lab, edited', 'other.scm': 'other, edited' })
  })

  // The old one was deleted first, so a new one that could not be written left
  // neither. The server takes no more than 5 MB, for one.
  test('an upload that cannot be written leaves the file it was to replace', async () => {
    await isStored({ 'lab.scm': 'lab, edited' })
    upload('lab.scm', 'new')
    vi.spyOn(console, 'error').mockReturnValue()
    vi.spyOn(server.stores.documents, 'write').mockRejectedValueOnce(new Error('413'))
    await answer('Overwrite file', 'Overwrite')
    await findByRole(document.body, 'dialog')
    expect(await server.files()).toMatchObject({ 'lab.scm': 'lab, edited' })
  })

  // An upload can take a while, and only one over the open file is in its way.
  test('the open file is still saved while another one uploads', async () => {
    const { documents } = server.stores
    const write = documents.write.bind(documents)
    let finish = () => { /* replaced below */ }
    const writes = vi.spyOn(documents, 'write').mockImplementationOnce(async (...args) => {
      await new Promise<void>((resolve) => { finish = resolve })
      return write(...args)
    })
    upload('new.scm', 'new')
    await vi.waitFor(() => { expect(writes).toHaveBeenCalled() })

    await isStored({ 'lab.scm': 'lab, edited' })
    finish()
    await shows('new')
  })

  test('uploading over the open file shows the new one', async () => {
    upload('lab.scm', 'new')
    await answer('Overwrite file', 'Overwrite')
    await shows('new')
    expect(await server.files()).toMatchObject({ 'lab.scm': 'new' })
  })

  test('signing out asks before losing the edits', async () => {
    const goOnline = await goOffline()
    await signOut()
    await answer('Sign out without saving?', 'Cancel')
    expect(editor().value).toBe('lab, edited')
    expect(restart).not.toHaveBeenCalled()

    await goOnline()
    await isStored({ 'lab.scm': 'lab, edited' })
    await signOut()
    await vi.waitFor(() => { expect(restart).toHaveBeenCalled() })
  })

  // Listing the files again is the last step, and must not take saving with it.
  test('deleting another file keeps the open one saving if the files cannot be listed', async () => {
    getByRole(document.body, 'button', { name: 'Actions for other.scm' }).click()
    await flushPromises()
    getByRole(document.body, 'menuitem', { name: 'Delete' }).click()
    await flushPromises()
    vi.spyOn(console, 'error').mockReturnValue()
    vi.spyOn(server.stores.files, 'list').mockRejectedValueOnce(new Error('no'))
    await answer('Delete file', 'Delete')
    type('lab, edited more')
    await vi.waitFor(async () => {
      expect(await server.files()).toEqual({
        'lab.scm': 'lab, edited more', 'picture.png': '\u0001',
      })
    })
  })

  test('uploading another file saves the open one', async () => {
    upload('new.scm', 'new')
    await shows('new')
    expect(await server.files()).toMatchObject({ 'lab.scm': 'lab, edited' })
  })

  async function pickAction(action: string) {
    getByRole(document.body, 'button', { name: 'Actions for lab.scm' }).click()
    await flushPromises()
    getByRole(document.body, 'menuitem', { name: new RegExp(action) }).click()
    await flushPromises()
  }

  async function askToRename() {
    await pickAction('Rename')
    const dialog = getByRole(document.body, 'dialog', { name: 'Rename file' })
    fireEvent.input(getByRole(dialog, 'textbox'), { target: { value: 'renamed.scm' } })
  }

  test('renaming it saves it first', async () => {
    await askToRename()
    await answer('Rename file', 'OK')
    expect(editor().value).toBe('lab, edited')
    await isStored({ 'renamed.scm': 'lab, edited' })
  })

  test.each<[string, () => Promise<void>, string, string]>([
    ['a rename', askToRename, 'Rename file', 'OK'],
    ['a delete', () => pickAction('Delete'), 'Delete file', 'Delete'],
    ['an upload over it', async () => {
      upload('lab.scm', 'new')
      await flushPromises()
    }, 'Overwrite file', 'Overwrite'],
  ])('%s that fails leaves it open, and saves it later', async (_, ask, dialog, button) => {
    await ask()
    const goOnline = await goOffline()
    await answer(dialog, button)
    // An uploaded file is read first, which takes a while on a busy computer.
    await vi.waitFor(() => { expect(fetch).toHaveBeenCalled() })
    await flushPromises()
    expect(editor().value).toBe('lab, edited')
    await goOnline()
    type('lab, edited more')
    await isStored({ 'lab.scm': 'lab, edited more' })
  })
})
