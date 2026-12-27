import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole, queryByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { FileSession, UnsavedEditsError } from '../../../src/app/web/file-session'
import { readStoredConfig, writeStoredConfig } from '../../../src/app/web/ide-config'
import { UnsavedEdits } from '../../../src/app/web/unsaved-edits'
import * as FS from '../../../src/fs'
import { setAccount } from '../../../src/fs/account'
import { BrowserProjects } from '../../../src/fs/browser-projects'
import ServerFileSystem from '../../../src/fs/server'
import { ServerProjects } from '../../../src/fs/server-projects'
import { initialize } from '../../../src/scamper'
import { required } from '../../dom'
import { SCRATCH, USER } from '../../stubs/file-server'
import { LiveServer } from '../../stubs/live-server'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { installStorage, uninstallStorage } from '../../stubs/opfs'

// The IDE on one of several projects of an account (#903), with the server's own code at
// the other end. Which project it opens is page-start.test.ts's business.

vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)
vi.mock(
  '../../../src/app/web/components/ResultsPane.vue',
  () => import('../../stubs/MockResultsPane.vue'),
)
const session = vi.hoisted(() => ({
  user: null as { id: string; name: string; email: string } | null,
  restart: vi.fn(),
}))
vi.mock('../../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: { signOut: () => Promise.resolve({ error: null }) },
    methods: { password: true },
    user: session.user,
  }),
  usesServerFiles: () => session.user !== null,
  restart: session.restart,
}))
const address = vi.hoisted(() => ({
  goToProject: vi.fn(),
  leaveFor: vi.fn(),
}))
vi.mock('../../../src/app/web/page-project', async (original) => ({
  ...await original<object>(),
  goToProject: address.goToProject,
  leaveFor: address.leaveFor,
}))

await initialize()

let server: LiveServer
let projects: ServerProjects
let lab: string
let unmount: (() => void) | undefined

beforeEach(async () => {
  installMemoryStorage()
  FakeLocks.install()
  setAccount(USER)
  session.user = { id: USER, name: 'Ada', email: 'ada@example.edu' }
  server = await LiveServer.start()
  projects = new ServerProjects(server.url)
  lab = await projects.create('lab 3')
  await server.stores.files.write(lab, 'main.scm', new TextEncoder().encode('"main"'))
  await server.put('lab.scm', '"lab"')
})

afterEach(async () => {
  unmount?.()
  unmount = undefined
  Connectivity.stop()
  setAccount(null)
  await server.stop()
  address.leaveFor.mockClear()
  address.goToProject.mockClear()
  session.restart.mockClear()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  FakeLocks.uninstall()
  uninstallMemoryStorage()
})

/** Opens the IDE on the project `id`. */
async function start(id: string) {
  await startOn(required(await projects.open(id), 'the project'))
}

async function startOn(files: FS.Backend) {
  FS.setBackend(files)
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await vi.waitFor(() => {
    expect(document.querySelector<HTMLElement>('.loading')?.style.display).toBe('none')
  })
}

const editor = () =>
  getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })

const fileButton = (name: string) =>
  queryByRole(document.body, 'button', { name: `Open ${name}` })

const isListed = (name: string, expected = true) =>
  vi.waitFor(() => { expect(fileButton(name) !== null).toBe(expected) }, { timeout: 5000 })

async function open(name: string, contents: string) {
  await isListed(name)
  fileButton(name)?.click()
  await vi.waitFor(() => {
    expect(editor().value).toBe(contents)
    expect(document.querySelector(`[data-file="${name}"] .selected`)).not.toBeNull()
  })
}

/** Answers the dialog called `title`, and @returns what it said. */
async function answer(title: string, button: string) {
  const dialog = await findByRole(document.body, 'dialog', { name: title }, { timeout: 5000 })
  const text = dialog.textContent
  getByRole(dialog, 'button', { name: button }).click()
  await flushPromises()
  return text
}

const filesIn = async (id: string) => {
  const { files } = server.stores
  const names = (await files.list(id)).map(({ name }) => name)
  return Object.fromEntries(await Promise.all(names.map(async (name) =>
    [name, new TextDecoder().decode(await files.read(id, name))] as const)))
}

test('shows the files of its project, and remembers it as the last one', async () => {
  await start(lab)
  await open('main.scm', '"main"')
  expect(fileButton('lab.scm')).toBeNull()
  expect(readStoredConfig()?.lastProject).toEqual({ [USER]: lab })
  fireEvent.input(editor(), { target: { value: '"changed"' } })
  await vi.waitFor(async () => { expect(await filesIn(lab)).toEqual({ 'main.scm': '"changed"' }) })
  expect(await filesIn(SCRATCH)).toEqual({ 'lab.scm': '"lab"' })
})

describe('the list of files has what is done elsewhere', () => {
  test('at once while a file is open', async () => {
    await start(SCRATCH)
    await open('lab.scm', '"lab"')
    await server.put('new.scm', '')
    await isListed('new.scm')
    await server.stores.documents.remove({ projectId: SCRATCH, name: 'new.scm' }, new Date())
    await isListed('new.scm', false)
  })

  test('once someone comes back to a page that has none open', async () => {
    await server.stores.documents.remove({ projectId: lab, name: 'main.scm' }, new Date())
    await start(lab)
    await server.stores.documents.write({ projectId: lab, name: 'new.scm' }, new Uint8Array())
    await flushPromises()
    expect(fileButton('new.scm')).toBeNull()
    window.dispatchEvent(new Event('focus'))
    await isListed('new.scm')
  })
})

describe('without the network', () => {
  const isOffline = () => document.querySelector('.account-offline') !== null
  let requests: string[]

  /** Takes the network away, and @returns what brings it back. */
  function unplug() {
    const real = globalThis.fetch
    requests = []
    vi.stubGlobal('fetch', (url: string) => {
      requests.push(url)
      return Promise.reject(new TypeError('Failed to fetch'))
    })
    return async () => {
      vi.stubGlobal('fetch', real)
      Connectivity.start(server.url)
      expect(await Connectivity.checkNow()).toBe('online')
      await flushPromises()
    }
  }

  // On a laptop that wakes up, the window has the focus first.
  test('coming back to the page takes no message, however often', async () => {
    await start(SCRATCH)
    await open('lab.scm', '"lab"')
    for (let i = 0; i < 2; i++) {
      const plugIn = unplug()
      window.dispatchEvent(new Event('focus'))
      await vi.waitFor(() => { expect(isOffline()).toBe(true) })
      await flushPromises()
      expect(queryByRole(document.body, 'dialog')).toBeNull()

      // Nor is there any use in asking again.
      requests = []
      window.dispatchEvent(new Event('focus'))
      await flushPromises()
      expect(requests).toEqual([])
      await plugIn()
      await vi.waitFor(() => { expect(isOffline()).toBe(false) })
    }
  })

  test('the list has what was missed once it is back', async () => {
    await start(lab)
    const plugIn = unplug()
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => { expect(isOffline()).toBe(true) })
    await server.stores.documents.write({ projectId: lab, name: 'new.scm' }, new Uint8Array())
    await plugIn()
    await isListed('new.scm')
  })
})

describe('a file that is moved to another project while it is open', () => {
  const moveOut = () =>
    projects.create('shared', { project: SCRATCH, folder: '', names: [], move: 'lab.scm' })

  test.each([['Open That Project', true], ['Stay Here', false]])(
    'is closed, with a message: %s', async (button, goes) => {
      await start(SCRATCH)
      await open('lab.scm', '"lab"')
      const id = await moveOut()
      expect(await answer('lab.scm was moved', button)).toContain('another project')
      expect(address.goToProject.mock.calls).toEqual(goes ? [[id]] : [])
      await isListed('lab.scm', false)
      expect(document.querySelector('.save-state')).toBeNull()
      expect(await filesIn(SCRATCH)).toEqual({})
    })

  test('has the edits that had not arrived before that', async () => {
    await start(SCRATCH)
    await open('lab.scm', '"lab"')
    await server.stop()
    fireEvent.input(editor(), { target: { value: '"mine"' } })
    const id = await moveOut()
    await server.start()
    expect(await answer('Your changes are saved', 'OK')).toContain('lab.scm in the project shared')
    await answer('lab.scm was moved', 'Stay Here')
    expect([await filesIn(SCRATCH), await filesIn(id)]).toEqual([{}, { 'lab.scm': '"mine"' }])
  }, 20_000)
})

test('a file that is moved stays open if its last edits can be kept nowhere', async () => {
  await start(SCRATCH)
  await open('lab.scm', '"lab"')
  await server.stop()
  const setItem = vi.spyOn(localStorage, 'setItem')
    .mockImplementation(() => { throw new Error('full') })
  fireEvent.input(editor(), { target: { value: '"mine"' } })
  const id = await projects.create('shared', {
    project: SCRATCH, folder: '', names: [], move: 'lab.scm',
  })
  await server.start()
  expect(await answer('Could not save lab.scm', 'OK')).toContain('Please copy them from the editor')
  expect(editor().value).toBe('"mine"')

  // There is room again.
  setItem.mockRestore()
  window.dispatchEvent(new Event('focus'))
  await answer('Your changes are saved', 'OK')
  await answer('lab.scm was moved', 'Stay Here')
  expect(await filesIn(id)).toEqual({ 'lab.scm': '"mine"' })
}, 20_000)

describe('edits from an earlier visit', () => {
  const keep = (project: string, filename: string) => {
    new UnsavedEdits(USER, '1').keep({ project, filename, contents: '"mine"', seen: [] })
  }

  test('go to their own project, and the message names it', async () => {
    keep(lab, 'more.scm')
    await start(SCRATCH)
    expect(await answer('Your changes are saved', 'OK')).toContain('more.scm in the project lab 3')
    expect(await filesIn(lab)).toEqual({ 'main.scm': '"main"', 'more.scm': '"mine"' })
  })

  test('go to Scratch if that is gone, and the message says so', async () => {
    const gone = await projects.create('gone')
    await projects.remove(gone)
    keep(gone, 'lab.scm')
    await start(lab)
    expect(await answer('Your changes are in Scratch', 'OK'))
      .toContain('lab (from this browser).scm, in your own project Scratch')
    expect(await filesIn(SCRATCH))
      .toEqual({ 'lab.scm': '"lab"', 'lab (from this browser).scm': '"mine"' })
  })
})

describe('the menu bar', () => {
  const link = () => getByRole(document.body, 'link', { name: 'Projects' })
  const follow = (how: MouseEventInit = {}) =>
    link().dispatchEvent(new MouseEvent('click', { bubbles: true, cancelable: true, ...how }))

  test('says which project it is, and leads to the others', async () => {
    await start(lab)
    expect(getByRole(document.body, 'navigation', { name: 'Project' }).textContent)
      .toBe('Projects/lab 3Share…')
    expect(link().getAttribute('href')).toBe('projects.html')
    follow()
    await vi.waitFor(() => { expect(address.leaveFor.mock.calls).toEqual([['projects.html']]) })
  })

  test.each([
    ['the projects', follow, 'projects.html'],
    ['one\'s account (#920)', async () => {
      getByRole(document.body, 'menuitem', { name: 'File' }).click()
      ;(await findByRole(document.body, 'menuitem', { name: 'Your Account…' })).click()
    }, 'projects.html#account'],
  ])('has the open file saved before it leaves for %s', async (_, leave, where) => {
    await start(lab)
    await open('main.scm', '"main"')
    fireEvent.input(editor(), { target: { value: '"mine"' } })
    await leave()
    await vi.waitFor(() => { expect(address.leaveFor.mock.calls).toEqual([[where]]) })
    expect(await filesIn(lab)).toEqual({ 'main.scm': '"mine"' })
  })

  test('waits until a folder has moved with all its files', async () => {
    await server.put('labs/a.scm', '1')
    await server.put('labs/b.scm', '2')
    await start(SCRATCH)
    getByRole(document.body, 'button', { name: 'Actions for labs' }).click()
    ;(await findByRole(document.body, 'menuitem', { name: 'Rename…' })).click()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Rename folder' })
    fireEvent.input(getByRole(dialog, 'textbox'), { target: { value: 'old labs' } })
    const { prototype } = ServerFileSystem
    const rename = Reflect.get(prototype, 'renameFile') as (...names: string[]) => Promise<void>
    let goOn = () => { /* none is held yet */ }
    const renames = vi.spyOn(prototype, 'renameFile')
      .mockImplementation(async function (this: ServerFileSystem, from, to) {
        // Someone leaves before the second file has moved.
        if (renames.mock.calls.length === 2) await new Promise<void>((go) => { goOn = go })
        return rename.call(this, from, to)
      })
    fireEvent.submit(required(dialog.querySelector('form'), 'the form'))
    await vi.waitFor(() => { expect(renames).toHaveBeenCalledTimes(2) })
    follow()
    await new Promise((resolve) => { setTimeout(resolve, 50) })
    expect(address.leaveFor).not.toHaveBeenCalled()
    goOn()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    expect(await filesIn(SCRATCH))
      .toEqual({ 'lab.scm': '"lab"', 'old labs/a.scm': '1', 'old labs/b.scm': '2' })
    renames.mockRestore()
  })

  test('asks if that cannot be saved', async () => {
    await start(lab)
    await open('main.scm', '"main"')
    await server.stop()
    const setItem = vi.spyOn(localStorage, 'setItem')
      .mockImplementation(() => { throw new Error('full') })
    fireEvent.input(editor(), { target: { value: '"mine"' } })
    follow()
    await answer('Leave without saving?', 'Cancel')
    expect(address.leaveFor).not.toHaveBeenCalled()
    expect(editor().value).toBe('"mine"')
    follow()
    await answer('Leave without saving?', 'Leave and lose changes')
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    // The browser does not ask as well.
    const leaving = new Event('beforeunload', { cancelable: true })
    window.dispatchEvent(leaving)
    expect(leaving.defaultPrevented).toBe(false)
    setItem.mockRestore()
    await server.start()
  })

  test('leaves a new tab to the browser', async () => {
    await start(lab)
    // Which goes on with what nobody prevents.
    expect(follow({ ctrlKey: true })).toBe(true)
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test('leads there with the keyboard as well, and does not open a menu then', async () => {
    await start(lab)
    fireEvent.keyDown(link(), { key: 'Enter' })
    fireEvent.keyDown(link(), { key: 'ArrowDown' })
    expect(queryByRole(document.body, 'menu')).toBeNull()
    fireEvent.click(getByRole(document.body, 'menuitem', { name: 'File' }))
    fireEvent.click(await findByRole(document.body, 'menuitem', { name: 'All Projects' }))
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
  })
})

describe('what is in this browser', () => {
  beforeEach(() => { installStorage() })
  afterEach(() => { uninstallStorage() })

  test.each([
    ['Scratch, whichever project is open', () => lab],
    ['Scratch, and is shown', () => SCRATCH],
  ])('is copied to %s', async (_, shown) => {
    const browser = await new BrowserProjects().openScratch()
    await browser.fs.saveFile('old.scm', '"old"')
    await start(shown())
    expect(await answer('Copy your files into your account?', 'Copy')).toContain('1 file')
    await vi.waitFor(async () => {
      expect(await filesIn(SCRATCH)).toEqual({ 'lab.scm': '"lab"', 'old.scm': '"old"' })
    })
    expect(await filesIn(lab)).toEqual({ 'main.scm': '"main"' })
    if (shown() === SCRATCH) await isListed('old.scm')
  })
})

describe('Copy to Project…', () => {
  /** Picks it in the menu of the file `name`. @returns the list to choose from */
  async function copy(name: string): Promise<HTMLSelectElement> {
    getByRole(document.body, 'button', { name: `Actions for ${name}` }).click()
    ;(await findByRole(document.body, 'menuitem', { name: 'Copy to Project…' })).click()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Copy to a project' })
    return getByRole<HTMLSelectElement>(dialog, 'combobox')
  }

  const choose = (list: HTMLSelectElement, name: string) => {
    const option = required([...list.options].find(({ text }) => text === name), name)
    fireEvent.change(list, { target: { value: option.value } })
  }

  test('offers those that one may change, and a new one', async () => {
    const { projects: all, shares } = server.stores
    for (const access of ['edit', 'view'] as const) {
      await all.create({ id: `bens-${access}`, ownerId: 'Ben', name: `Ben's to ${access}` })
      await shares.addLink(`bens-${access}`, access)
      const { links } = await shares.sharingOf(`bens-${access}`)
      await shares.follow(USER, required(links[access], 'the link'))
    }
    await projects.setArchived(await projects.create('Old'), true)
    await start(SCRATCH)
    const { options } = await copy('lab.scm')
    expect([...options].map(({ text }) => text).sort())
      .toEqual(['A new project…', 'Ben\'s to edit (from Ben)', 'lab 3'])
  })

  test('copies the file as it is in the editor, out of its folder', async () => {
    await server.put('labs/a.scm', '1')
    await start(SCRATCH)
    getByRole(document.body, 'button', { name: 'Folder labs' }).click()
    await open('labs/a.scm', '1')
    fireEvent.input(editor(), { target: { value: '2' } })
    choose(await copy('labs/a.scm'), 'lab 3')
    await answer('Copy to a project', 'Copy')
    expect(await answer('Copied a.scm', 'Stay Here')).toContain('The project lab 3 has its own copy')
    expect(await filesIn(lab)).toEqual({ 'main.scm': '"main"', 'a.scm': '2' })
    expect(await filesIn(SCRATCH)).toEqual({ 'lab.scm': '"lab"', 'labs/a.scm': '2' })
    expect(address.goToProject).not.toHaveBeenCalled()
  })

  test('goes to the project if that is wanted', async () => {
    await start(SCRATCH)
    choose(await copy('lab.scm'), 'lab 3')
    await answer('Copy to a project', 'Copy')
    await answer('Copied lab.scm', 'Open That Project')
    await vi.waitFor(() => {
      expect(address.leaveFor.mock.calls).toEqual([[expect.stringMatching(`\\?project=${lab}$`)]])
    })
  })

  test('has the open file saved before it goes there', async () => {
    await start(SCRATCH)
    await open('lab.scm', '"lab"')
    choose(await copy('lab.scm'), 'lab 3')
    await answer('Copy to a project', 'Copy')
    await findByRole(document.body, 'dialog', { name: 'Copied lab.scm' }, { timeout: 5000 })
    fireEvent.input(editor(), { target: { value: '"later"' } })
    await answer('Copied lab.scm', 'Open That Project')
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    expect(await filesIn(SCRATCH)).toEqual({ 'lab.scm': '"later"' })
    // The copy is one of its own.
    expect(await filesIn(lab)).toEqual({ 'main.scm': '"main"', 'lab.scm': '"lab"' })
  })

  test('copies no file that is not saved as it is in the editor', async () => {
    await start(SCRATCH)
    await open('lab.scm', '"lab"')
    const list = await copy('lab.scm')
    vi.spyOn(FileSession.prototype, 'finishOpenFile').mockRejectedValue(new UnsavedEditsError())
    choose(list, 'lab 3')
    await answer('Copy to a project', 'Copy')
    await answer('Could not save lab.scm', 'OK')
    expect(await filesIn(lab)).toEqual({ 'main.scm': '"main"' })
  })

  test('needs the server', async () => {
    await start(SCRATCH)
    await isListed('lab.scm')
    vi.stubGlobal('fetch', () => Promise.reject(new TypeError('Failed to fetch')))
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => {
      expect(document.querySelector('.account-offline')).not.toBeNull()
    })
    const list = vi.spyOn(ServerProjects.prototype, 'list')
    getByRole(document.body, 'button', { name: 'Actions for lab.scm' }).click()
    ;(await findByRole(document.body, 'menuitem', { name: 'Copy to Project…' })).click()
    await answer('Scamper is offline', 'OK')
    expect(list).not.toHaveBeenCalled()
  })

  test('makes a new project for it', async () => {
    await start(SCRATCH)
    choose(await copy('lab.scm'), 'A new project…')
    await answer('Copy to a project', 'Copy')
    const dialog = await findByRole(document.body, 'dialog', { name: 'New project' })
    fireEvent.input(getByRole(dialog, 'textbox'), { target: { value: 'Lab 4' } })
    await answer('New project', 'Create')
    expect(await answer('Copied lab.scm', 'Stay Here')).toContain('The project Lab 4 has')
    const made = required((await projects.list()).find(({ name }) => name === 'Lab 4'), 'it')
    expect(await filesIn(made.id)).toEqual({ 'lab.scm': '"lab"' })
  })

  test('replaces no file, and says so', async () => {
    await server.put('main.scm', '"other"')
    await start(SCRATCH)
    choose(await copy('main.scm'), 'lab 3')
    await answer('Copy to a project', 'Copy')
    const dialog = await vi.waitFor(() =>
      required(document.querySelector('dialog[open]'), 'the message'))
    await vi.waitFor(() => {
      expect(dialog.textContent).toContain('There is a file called main.scm already')
    })
    expect(await filesIn(lab)).toEqual({ 'main.scm': '"main"' })
  })
})

describe('the page starts again', () => {
  const stored = { lastOpenedFilename: null, lastVersionAccessed: '999.0.0', localFilesOffered: true }

  test('without its project after signing out', async () => {
    writeStoredConfig(stored)
    await start(lab)
    getByRole(document.body, 'button', { name: 'Sign out' }).click()
    await vi.waitFor(() => { expect(session.restart).toHaveBeenCalled() })
    expect(session.restart.mock.calls[0][0] ?? false).toBe(false)
  })

  /** Someone signs in or out in another tab. */
  const change = () => window.dispatchEvent(
    new StorageEvent('storage', { key: 'scamper-account-changed', newValue: '1' }))

  test('with its project if someone signs in or out in another tab', async () => {
    writeStoredConfig(stored)
    await start(lab)
    change()
    expect(session.restart.mock.calls).toEqual([[true]])
    expect(address.goToProject).not.toHaveBeenCalled()
  })

  test('without it if the session has ended and nobody signs in', async () => {
    writeStoredConfig(stored)
    await start(lab)
    vi.stubGlobal('fetch', () => Promise.resolve(new Response('', { status: 401 })))
    window.dispatchEvent(new Event('focus'))
    const dialog = await findByRole(document.body, 'dialog')
    expect(dialog.textContent).toContain('Your session ended')
    const fetch = vi.fn()
    vi.stubGlobal('fetch', fetch)
    window.dispatchEvent(new Event('focus'))
    await flushPromises()
    expect(fetch).not.toHaveBeenCalled()
    getByRole(dialog, 'button', { name: 'Keep working in this browser instead' }).click()
    await vi.waitFor(() => { expect(session.restart.mock.calls).toEqual([[false]]) })
  })

  describe('once someone signs in who was not', () => {
    beforeEach(() => {
      writeStoredConfig(stored)
      session.user = null
      setAccount(null)
    })
    const inBrowser = () => FS.localBackend(new MockFileSystem(), {
      id: 'scratch', name: 'Scratch', owner: 'You', role: 'owner', others: [], isScratch: true,
    })

    test('with the one that they used last', async () => {
      await startOn(inBrowser())
      change()
      expect(session.restart.mock.calls).toEqual([[false]])
    })
  })
})
