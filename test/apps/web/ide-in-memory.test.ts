import {
  findByRole,
  fireEvent,
  getAllByRole,
  getByLabelText,
  getByRole,
  queryAllByRole,
  queryByRole,
} from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { initializeBackend } from '../../../src/app/web/server-session'
import * as FS from '../../../src/fs'
import { setAccount } from '../../../src/fs/account'
import { MemoryFileSystem } from '../../../src/fs/memory'
import { ServerProjects } from '../../../src/fs/server-projects'
import Scamper, { initialize } from '../../../src/scamper'
import { answer, button, says } from '../page'
import { BASE_URL, SCRATCH, USER } from '../../stubs/file-server'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { mockEditorHandle } from '../../stubs/mock-editor-handle'
import { PASSWORD, Site } from '../../stubs/site'

// The IDE in a window whose browser keeps no files (#915): they are only in the page. How it
// gets there is the business of `window-without-file-storage.test.ts`.

vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)
vi.mock(
  '../../../src/app/web/components/ResultsPane.vue',
  () => import('../../stubs/MockResultsPane.vue'),
)
const { goToProject, restart } = vi.hoisted(() => ({ goToProject: vi.fn(), restart: vi.fn() }))
vi.mock('../../../src/app/web/page-project', async (original) => ({
  ...await original<object>(),
  goToProject,
}))
vi.mock('../../../src/app/web/server-session', async (original) => ({
  ...await original<object>(),
  restart,
}))

await initialize()

const NOTICE = 'Your files are only in this page. They are gone once you close or reload it.'

let site: Site
let locks: FakeLocks
let files: MemoryFileSystem
let unmount: (() => void) | undefined

beforeEach(() => {
  installMemoryStorage()
  locks = FakeLocks.install()
  site = Site.install()
  site.user = null
  vi.spyOn(console, 'warn').mockReturnValue()
})

afterEach(() => {
  unmount?.()
  unmount = undefined
  Connectivity.stop()
  setAccount(null)
  goToProject.mockClear()
  restart.mockClear()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  FakeLocks.uninstall()
  uninstallMemoryStorage()
})

/** Opens the IDE as `ide.ts` does there, once somebody works without saving. */
async function start(contents: Record<string, string> = {}) {
  // Which finds out about the server before it fails. jsdom has no storage for files.
  await expect(initializeBackend()).rejects.toThrow('cannot keep files')
  files = new MemoryFileSystem()
  for (const [name, text] of Object.entries(contents)) await files.saveFile(name, text)
  FS.setBackend({ ...FS.localBackend(files), isInMemory: true })
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await vi.waitFor(() => {
    expect(document.querySelector<HTMLElement>('.loading')?.style.display).toBe('none')
  })
}

const isListed = (name: string) => vi.waitFor(() => { button(`Open ${name}`) })

/** @returns whether the browser asks before the page is left */
function asksOnLeaving(): boolean {
  const leaving = new Event('beforeunload', { cancelable: true })
  window.dispatchEvent(leaving)
  return leaving.defaultPrevented
}

const signInDialog = () => queryByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })

/** Signs in with the dialog, as far as sending the password. @returns the dialog */
async function signIn(password = PASSWORD): Promise<HTMLElement> {
  button('Sign in to save your files').click()
  await flushPromises()
  const dialog = getByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
  fireEvent.input(getByLabelText(dialog, 'Email'), { target: { value: 'ada@example.edu' } })
  fireEvent.input(getByLabelText(dialog, 'Password'), { target: { value: password } })
  await flushPromises()
  getByRole(dialog, 'button', { name: 'Sign in' }).click()
  return dialog
}

/** @returns the Scratch of the account */
const account = () => new ServerProjects(BASE_URL).openScratch()

/** @returns the files there, by their names */
async function inAccount(): Promise<Record<string, string>> {
  const { fs } = await account()
  const names = (await fs.getFileList()).map(({ name }) => name)
  return Object.fromEntries(await Promise.all(
    names.map(async (name) => [name, await fs.loadFile(name)] as const)))
}

/** Holds up the reading of files here. @returns that, and what lets it go on */
function holdReading() {
  let finish: () => void = () => undefined
  const load = files.loadBytes.bind(files)
  const reading = vi.spyOn(files, 'loadBytes').mockImplementation(async (name) => {
    await new Promise<void>((resolve) => { finish = resolve })
    return load(name)
  })
  return { reading, finish: () => { finish() } }
}

const closeDialog = (dialog: HTMLElement) => {
  getByRole(dialog, 'button', { name: 'Keep working in this browser instead' }).click()
}

/** Checks that the page has stayed as it was, with nobody signed in. */
async function hasStayed(...names: string[]) {
  await vi.waitFor(() => { expect(site.user).toBeNull() })
  await flushPromises()
  expect(goToProject).not.toHaveBeenCalled()
  expect(signInDialog()).toBeNull()
  button('Sign in to save your files')
  for (const name of names) button(`Open ${name}`)
  expect(asksOnLeaving()).toBe(true)
}

describe('while someone works', () => {
  test('a notice says so, once, and offers to download what there is', async () => {
    await start()
    const notices = getAllByRole(document.body, 'status')
      .filter((status) => status.textContent.includes('only in this page'))
    expect(notices.map((notice) => notice.textContent.trim())).toEqual([NOTICE])
    expect(queryByRole(document.body, 'button', { name: 'Download all files' })).toBeNull()

    button('Create file').click()
    await answer('New file', 'OK', 'a.scm')
    await isListed('a.scm')
    button('Download all files').click()
    await answer('Export files', 'Cancel')
    expect(await files.fileExists('a.scm')).toBe(true)
  })

  test('the browser asks before the page is left, if there is a file', async () => {
    await start()
    expect(asksOnLeaving()).toBe(false)
    button('Create file').click()
    await answer('New file', 'OK', 'a.scm')
    await isListed('a.scm')
    expect(asksOnLeaving()).toBe(true)
  })

  test('nothing leads to other projects, or offers to share', async () => {
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    expect(queryByRole(document.body, 'link', { name: 'Projects' })).toBeNull()
    const items = () => queryAllByRole(document.body, 'menuitem').map((item) => item.textContent)
    button('Actions for a.scm').click()
    await vi.waitFor(() => { expect(items().join()).toContain('Duplicate…') })
    expect(items().join()).not.toMatch(/Project|Share/)
    fireEvent.keyDown(document.body, { key: 'Escape' })
    getByRole(document.body, 'menuitem', { name: 'File' }).click()
    await vi.waitFor(() => { expect(items().join()).toContain('Export All as Zip…') })
    expect(items().join()).not.toMatch(/Project|Share/)
  })

  test('other tabs neither keep it from starting, nor have it start over', async () => {
    locks.hold('scamper-single-instance')
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    expect(document.body.textContent).not.toContain('another tab')
    window.dispatchEvent(new StorageEvent('storage', { key: 'scamper-account-changed', newValue: '1' }))
    await flushPromises()
    expect(restart).not.toHaveBeenCalled()
  })
})

describe('signing in', () => {
  test('takes the files along to the Scratch of the account, and asks nothing', async () => {
    await start({ 'a.scm': '1', 'labs/b.scm': '2', '.old.scm.history': '{}' })
    await isListed('a.scm')
    button('Open a.scm').click()
    const editor = getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })
    await vi.waitFor(() => { expect(editor.value).toBe('1') })
    fireEvent.input(editor, { target: { value: 'typed just now' } })
    const dialog = await signIn()
    expect(dialog.textContent).toContain('copies the files of this page into your account')
    await vi.waitFor(() => { expect(goToProject.mock.calls).toEqual([[SCRATCH]]) })
    // Without the histories, as the dialog says.
    expect(await inAccount()).toEqual({ 'a.scm': 'typed just now', 'labs/b.scm': '2' })
    // Which has the other tabs start over.
    expect(localStorage.getItem('scamper-account-changed')).not.toBeNull()
    // What is typed until the next page is there would be lost, so the file is closed.
    expect(mockEditorHandle.adapter?.isLoaded()).toBe(false)
    expect(await files.loadFile('a.scm')).toBe('typed just now')
    // The second time is after the browser's Stop button, which keeps this page.
    expect([asksOnLeaving(), asksOnLeaving()]).toEqual([false, true])
  })

  // Someone else can have written it, and the dialog is on the page that it is on (#1005).
  test('stops the program first', async () => {
    await start({ 'a.scm': '(import html)\n(on-keydown! (lambda (key) (error key)))' })
    await isListed('a.scm')
    button('Open a.scm').click()
    const results = getByRole(document.body, 'status', { name: 'Results' })
    const press = async (key: string) => {
      fireEvent.keyDown(document.body, { key })
      await flushPromises()
    }
    await vi.waitFor(async () => {
      await press('before')
      expect(results.textContent).toContain('before')
    })
    button('Sign in to save your files').click()
    await press('after')
    expect(results.textContent).not.toContain('after')

    // With Autorun, it goes on from its beginning.
    closeDialog(getByRole(document.body, 'dialog', { name: 'Sign in to Scamper' }))
    await vi.waitFor(async () => {
      await press('again')
      expect(results.textContent).toContain('again')
    })
  })

  // It could take the keys that are typed, as another page in this one does.
  test('takes what programs show off the page, until the dialog is closed', async () => {
    await start({ 'a.scm': '(+ 1 2)' })
    await isListed('a.scm')
    button('Open a.scm').click()
    const results = getByRole(document.body, 'status', { name: 'Results' })
    await vi.waitFor(() => { expect(results.textContent).toContain('3') })
    button('Open a REPL').click()
    const repl = await findByRole(document.body, 'region', { name: 'REPL' })

    button('Sign in to save your files').click()
    await flushPromises()
    expect([results.isConnected, repl.isConnected]).toEqual([false, false])
    closeDialog(getByRole(document.body, 'dialog', { name: 'Sign in to Scamper' }))
    await flushPromises()
    expect([results.isConnected, repl.isConnected]).toEqual([true, true])
    expect(results.textContent).toContain('3')
  })

  test('runs nothing that was still loading', async () => {
    await start({ 'a.scm': '(+ 1 2)' })
    await isListed('a.scm')
    const executing = vi.spyOn(Scamper.getInstance(), 'execute')
    const load = files.loadFile.bind(files)
    let finish: () => void = () => undefined
    vi.spyOn(files, 'loadFile').mockImplementation(async (name) => {
      await new Promise<void>((resolve) => { finish = resolve })
      return load(name)
    })
    button('Open a.scm').click()
    await flushPromises()
    button('Sign in to save your files').click()
    finish()
    await vi.waitFor(() => { expect(mockEditorHandle.adapter?.getDoc()).toBe('(+ 1 2)') })
    await flushPromises()
    expect(executing).not.toHaveBeenCalled()
  })

  test('has nothing to say about files if there are none', async () => {
    await start()
    const dialog = await signIn()
    expect(dialog.textContent).not.toContain('copies the files')
    await vi.waitFor(() => { expect(goToProject.mock.calls).toEqual([[SCRATCH]]) })
  })

  test('replaces nothing in the account, and says what is called otherwise', async () => {
    await (await account()).fs.saveFile('a.scm', 'theirs')
    await start({ 'a.scm': 'mine' })
    await isListed('a.scm')
    await signIn()
    expect(await answer('Some copies were renamed', 'OK'))
      .toContain('a.scm -> a (from this browser).scm')
    await vi.waitFor(() => { expect(goToProject).toHaveBeenCalledOnce() })
    expect(await inAccount()).toEqual({ 'a.scm': 'theirs', 'a (from this browser).scm': 'mine' })
  })

  describe('if a file cannot be copied', () => {
    beforeEach(async () => {
      await (await account()).fs.saveFile('a.scm', 'theirs')
      await start({ 'a.scm': '1', 'b.scm': '2' })
      await isListed('b.scm')
      const load = files.loadBytes.bind(files)
      vi.spyOn(files, 'loadBytes').mockImplementation((name) =>
        name === 'b.scm' ? Promise.reject(new Error('It is broken.')) : load(name))
      await signIn()
    })

    test('says which, and stays', async () => {
      const dialog = await findByRole(document.body, 'dialog', { name: 'Some files were not copied' })
      // Where Enter does no harm.
      expect(getByRole(dialog, 'button', { name: 'Stay Here' }).hasAttribute('autofocus')).toBe(true)
      const said = await answer('Some files were not copied', 'Stay Here')
      expect(said).toContain('b.scm: It is broken.')
      expect(said).not.toContain('a.scm: ')
      expect(said).toContain('a.scm -> a (from this browser).scm')
      await hasStayed('a.scm', 'b.scm')
    })

    test('goes without it only if the student wants that', async () => {
      await answer('Some files were not copied', 'Go Without Them')
      await vi.waitFor(() => { expect(goToProject.mock.calls).toEqual([[SCRATCH]]) })
      expect(await inAccount()).toEqual({ 'a.scm': 'theirs', 'a (from this browser).scm': '1' })
      expect(asksOnLeaving()).toBe(false)
    })
  })

  test('stays if the server goes away meanwhile, and can be tried once more', async () => {
    await start({ 'a.scm': '1', 'b.scm': '2' })
    await isListed('a.scm')
    site.isAway = (url) => url.endsWith('b.scm')
    await signIn()
    expect(await answer('Could not copy your files into your account', 'OK'))
      .toContain('They are all still in this page')
    await hasStayed('a.scm', 'b.scm')

    site.isAway = () => false
    await signIn()
    await vi.waitFor(() => { expect(goToProject).toHaveBeenCalledOnce() })
    // What the first try copied is not there twice.
    expect(await inAccount()).toEqual({ 'a.scm': '1', 'b.scm': '2' })
  })

  describe('once more, after some files were copied and then changed here', () => {
    beforeEach(async () => {
      // Theirs has the text of another file that is copied.
      await (await account()).fs.saveFile('b.scm', 'first a')
      await start({ 'a.scm': 'first a', 'b.scm': 'first b', 'z.scm': 'z' })
      await isListed('z.scm')
      site.isAway = (url) => url.endsWith('z.scm')
      await signIn()
      await answer('Could not copy your files into your account', 'OK')
      await hasStayed('a.scm')
      site.isAway = () => false
      await files.saveFile('a.scm', 'second a')
      await files.saveFile('b.scm', 'second b')
    })

    test('replaces those copies, and nothing else', async () => {
      await signIn()
      expect(await answer('Some copies were renamed', 'OK')).not.toContain('a.scm -> ')
      await vi.waitFor(() => { expect(goToProject).toHaveBeenCalledOnce() })
      expect(await inAccount()).toEqual({
        'a.scm': 'second a', 'b.scm': 'first a', 'b (from this browser).scm': 'second b', 'z.scm': 'z',
      })
    })

    test('replaces nothing of someone else who signs in then', async () => {
      const projects = new ServerProjects(BASE_URL)
      const id = await projects.create('Scratch of someone else')
      const theirs = await projects.open(id)
      await theirs?.fs.saveFile('a.scm', 'first a')
      vi.spyOn(ServerProjects.prototype, 'openScratch')
        .mockImplementation(async () => (await projects.open(id)) ?? FS.getBackend())
      await signIn()
      await answer('Some copies were renamed', 'OK')
      await vi.waitFor(() => { expect(goToProject.mock.calls).toEqual([[id]]) })
      expect(await inAccount()).toEqual({
        'a.scm': 'first a', 'a (from this browser).scm': 'second a', 'b.scm': 'second b', 'z.scm': 'z',
      })
    })
  })

  test('copies nothing if the browser keeps no cookies, and says so (#955)', async () => {
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    site.keepsCookies = false
    const dialog = await signIn()
    await says('allow cookies for this site')
    closeDialog(dialog)
    await hasStayed('a.scm')
    expect(await inAccount()).toEqual({})
  })

  test('says so too if the server did not answer the dialog about that', async () => {
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    site.keepsCookies = false
    let asked = 0
    site.isAway = (url) => url.endsWith('/get-session') && asked++ === 0
    await signIn()
    expect(await answer('Could not copy your files into your account', 'OK'))
      .toContain('It may be set to block cookies.')
    await hasStayed('a.scm')
    expect(await inAccount()).toEqual({})
  })

  test('says that it copies, which stops a program that would go on writing', async () => {
    await start({ 'a.scm': '(define f (lambda () (f)))\n(f)', 'b.scm': '2' })
    await isListed('a.scm')
    button('Open a.scm').click()
    await vi.waitFor(() => { expect(mockEditorHandle.adapter?.isLoaded()).toBe(true) })
    button(/^(Autorun|Run)$/).click()
    await vi.waitFor(() => { button('Stop') })

    const { reading, finish } = holdReading()
    const dialog = await signIn()
    await vi.waitFor(() => { expect(reading).toHaveBeenCalled() })
    expect(getByRole(dialog, 'status').textContent)
      .toBe('Copying your files into your account…')
    expect(queryByRole(document.body, 'button', { name: 'Stop', hidden: true })).toBeNull()
    finish()
    await vi.waitFor(() => { expect(goToProject).toHaveBeenCalledOnce() })
  })

  test('stays if the dialog is closed before all of it is done', async () => {
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    const { reading, finish } = holdReading()
    const dialog = await signIn()
    await vi.waitFor(() => { expect(reading).toHaveBeenCalled() })
    closeDialog(dialog)
    finish()
    await hasStayed('a.scm')
  })

  test('copies nothing if the dialog is closed while the password is checked', async () => {
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    const users: (string | null)[] = []
    Object.defineProperty(site, 'user', {
      get: () => users.at(-1) ?? null,
      set: (user: string | null) => users.push(user),
    })
    closeDialog(await signIn())
    await vi.waitFor(() => { expect(users).toEqual([USER, null]) })
    await hasStayed('a.scm')
    expect(await inAccount()).toEqual({})
  })

  test('with a wrong password changes nothing', async () => {
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    await signIn('wrong')
    await says('Wrong password')
    expect(goToProject).not.toHaveBeenCalled()
    expect(signInDialog()).not.toBeNull()
  })
})
