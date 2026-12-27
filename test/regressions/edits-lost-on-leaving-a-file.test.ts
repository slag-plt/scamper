import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import * as FS from '../../src/fs'
import { ServerUnreachableError } from '../../src/fs/unreachable'
import { MockFileSystem } from '../stubs/mock-file-system'
import { installMemoryStorage, uninstallMemoryStorage } from '../stubs/memory-storage'
import { initialize } from '../../src/scamper'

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

let fs: MockFileSystem
let unmount: () => void

// Every test starts with an edit in lab.scm that is not saved yet.
beforeEach(async () => {
  installMemoryStorage()
  fs = new MockFileSystem()
  await fs.saveFile('lab.scm', 'lab')
  await fs.saveFile('other.scm', 'other')
  await fs.saveBytes('picture.png', new Uint8Array([1]))
  FS.setBackend(FS.localBackend(fs))
  await mountIde()
})

async function mountIde() {
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await findByRole(document.body, 'button', { name: 'Create file' })
  await flushPromises()
  await open('lab.scm')
  type('lab, edited')
}

afterEach(() => {
  unmount()
  Connectivity.stop()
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
  const dialog = getByRole(document.body, 'dialog', { name: title })
  getByRole(dialog, 'button', { name: button }).click()
  await flushPromises()
}

/** Saves as the IDE does when the student switches to another tab. */
async function hideTab() {
  window.dispatchEvent(new Event('pagehide'))
  await flushPromises()
}

async function reconnect() {
  vi.stubGlobal('fetch', () => Promise.resolve({ ok: true, status: 200 } as Response))
  Connectivity.start('https://files.example/api/v1')
  await Connectivity.checkNow()
  await flushPromises()
}

/** Makes each request fail until the returned function is called. */
function dropConnection(): () => Promise<void> {
  const fail = () => Promise.reject(new ServerUnreachableError())
  const requests = [
    vi.spyOn(fs, 'saveFile').mockImplementation(fail),
    vi.spyOn(fs, 'loadFile').mockImplementation(fail),
    vi.spyOn(fs, 'getFileList').mockImplementation(fail),
    vi.spyOn(fs, 'renameFile').mockImplementation(fail),
    vi.spyOn(fs, 'deleteFile').mockImplementation(fail),
  ]
  return async () => {
    requests.forEach((request) => { request.mockRestore() })
    await reconnect()
  }
}

async function signOut() {
  getByRole(document.body, 'button', { name: 'Sign out' }).click()
  await flushPromises()
}

const failOneSave = () =>
  vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new ServerUnreachableError())

describe('opening another file', () => {
  test('when the connection has just dropped keeps the open one, and saves it later', async () => {
    const restore = dropConnection()
    await open('other.scm')
    expect(editor().value).toBe('lab, edited')

    await restore()
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
    type('lab, edited more')
    await hideTab()
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited more')
  })

  test.each(['other.scm', 'picture.png'])(
    'keeps the open one if just its save fails: %s', async (filename) => {
      failOneSave()
      await open(filename)
      expect(editor().value).toBe('lab, edited')
    })

  // Something else can have made it a moment before, such as New File.
  test('shows the files as they are now, even if it fails', async () => {
    await fs.saveFile('made just now.scm', '')
    failOneSave()
    await open('other.scm')
    expect(queryByRole(document.body, 'button', { name: 'Open made just now.scm' }))
      .not.toBeNull()
  })

  test('keeps the open one if just the other one cannot be loaded', async () => {
    vi.spyOn(fs, 'loadFile').mockRejectedValueOnce(new ServerUnreachableError())
    await open('other.scm')
    expect(editor().value).toBe('lab, edited')

    type('lab, edited more')
    await reconnect()
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited more')
  })
})

describe('File > Close File', () => {
  const question = 'Close without saving?'

  test('while offline asks before losing the edits', async () => {
    Connectivity.reportUnreachable()
    await closeFile()
    await answer(question, 'Cancel')
    expect(editor().value).toBe('lab, edited')

    await closeFile()
    await answer(question, 'Close and lose changes')
    expect(editor().value).not.toBe('lab, edited')
    expect(await fs.loadFile('lab.scm')).toBe('lab')
  })

  test('while offline just closes a file that is saved', async () => {
    type('lab')
    Connectivity.reportUnreachable()
    await closeFile()
    expect(queryByRole(document.body, 'dialog', { name: question })).toBeNull()
    expect(editor().value).not.toBe('lab')
  })

  test('saves what was typed while a save was running', async () => {
    const save = fs.saveFile.bind(fs)
    let finish = () => { /* replaced below */ }
    vi.spyOn(fs, 'saveFile').mockImplementationOnce(async (...args) => {
      await new Promise<void>((resolve) => { finish = resolve })
      await save(...args)
    })
    await hideTab()
    type('lab, edited twice')
    await closeFile()
    finish()
    await flushPromises()
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited twice')
  })
})

describe('other ways to leave a file', () => {
  test('declining to overwrite a file leaves autosave running', async () => {
    unmount()
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    try {
      await mountIde()
      await open('other.scm')
      upload('lab.scm', 'new')
      await flushPromises()
      await answer('Overwrite file', 'Cancel')

      type('other, edited')
      vi.advanceTimersByTime(3000)
      await flushPromises()
      expect(await fs.loadFile('other.scm')).toBe('other, edited')
    } finally {
      vi.useRealTimers()
    }
  })

  // The old one was deleted first, so a new one that could not be written left
  // neither. The server takes no more than 5 MB, for one.
  test('an upload that cannot be written leaves the file it was to replace', async () => {
    await hideTab()
    upload('lab.scm', 'new')
    await flushPromises()
    vi.spyOn(fs, 'saveFile').mockRejectedValueOnce(new Error('413'))
    await answer('Overwrite file', 'Overwrite')
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
  })

  // An upload can take a while, and only one over the open file is in its way.
  test('the open file is still saved while another one uploads', async () => {
    const save = fs.saveFile.bind(fs)
    let finish = () => { /* replaced below */ }
    const saves = vi.spyOn(fs, 'saveFile').mockImplementationOnce(async (...args) => {
      await new Promise<void>((resolve) => { finish = resolve })
      await save(...args)
    })
    upload('new.scm', 'new')
    await vi.waitFor(() => { expect(saves).toHaveBeenCalled() })

    await hideTab()
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
    finish()
    await vi.waitFor(() => { expect(editor().value).toBe('new') })
  })

  test('uploading over the open file shows the new one', async () => {
    upload('lab.scm', 'new')
    await flushPromises()
    await answer('Overwrite file', 'Overwrite')
    await vi.waitFor(() => { expect(editor().value).toBe('new') })
    expect(await fs.loadFile('lab.scm')).toBe('new')
  })

  test('signing out asks before losing the edits', async () => {
    failOneSave()
    await signOut()
    expect(getByRole(document.body, 'dialog').textContent).toContain('server cannot be reached')
    await answer('Sign out without saving?', 'Cancel')
    expect(editor().value).toBe('lab, edited')
    expect(restart).not.toHaveBeenCalled()

    await reconnect()
    await signOut()
    expect(restart).toHaveBeenCalled()
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
  })

  // Listing the files again is the last step, and must not take autosave with it.
  test('deleting another file keeps autosave running if the files cannot be listed', async () => {
    // Once more, for its autosave to be on this clock.
    unmount()
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    try {
      await mountIde()
      getByRole(document.body, 'button', { name: 'Actions for other.scm' }).click()
      await flushPromises()
      getByRole(document.body, 'menuitem', { name: 'Delete' }).click()
      await flushPromises()
      vi.spyOn(fs, 'getFileList').mockRejectedValueOnce(new Error('no'))
      await answer('Delete file', 'Delete')
      vi.advanceTimersByTime(3000)
      await flushPromises()
      expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
    } finally {
      vi.useRealTimers()
    }
  })

  test('uploading another file saves the open one', async () => {
    upload('new.scm', 'new')
    await vi.waitFor(() => { expect(editor().value).toBe('new') })
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited')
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
    expect(await fs.loadFile('renamed.scm')).toBe('lab, edited')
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
    const restore = dropConnection()
    await answer(dialog, button)
    expect(editor().value).toBe('lab, edited')
    await restore()
    type('lab, edited more')
    await hideTab()
    expect(await fs.loadFile('lab.scm')).toBe('lab, edited more')
  })
})
