import {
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
import { initialize } from '../../../src/scamper'
import { answer, button, says } from '../page'
import { BASE_URL, SCRATCH } from '../../stubs/file-server'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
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
    await start({ 'a.scm': '1', 'labs/b.scm': '2' })
    await isListed('a.scm')
    button('Open a.scm').click()
    const editor = getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })
    await vi.waitFor(() => { expect(editor.value).toBe('1') })
    fireEvent.input(editor, { target: { value: 'typed just now' } })
    const dialog = await signIn()
    expect(dialog.textContent).toContain('copies the files of this page into your account')
    await vi.waitFor(() => { expect(goToProject.mock.calls).toEqual([[SCRATCH]]) })
    expect(await inAccount()).toEqual({ 'a.scm': 'typed just now', 'labs/b.scm': '2' })
    expect(asksOnLeaving()).toBe(false)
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
      await start({ 'a.scm': '1', 'b.scm': '2' })
      await isListed('b.scm')
      const load = files.loadBytes.bind(files)
      vi.spyOn(files, 'loadBytes').mockImplementation((name) =>
        name === 'b.scm' ? Promise.reject(new Error('It is broken.')) : load(name))
      await signIn()
    })

    test('says which, and stays', async () => {
      const said = await answer('Some files were not copied', 'Stay Here')
      expect(said).toContain('b.scm: It is broken.')
      expect(said).not.toContain('a.scm')
      await hasStayed('a.scm', 'b.scm')
    })

    test('goes without it only if the student wants that', async () => {
      await answer('Some files were not copied', 'Go Without Them')
      await vi.waitFor(() => { expect(goToProject.mock.calls).toEqual([[SCRATCH]]) })
      expect(await inAccount()).toEqual({ 'a.scm': '1' })
      expect(asksOnLeaving()).toBe(false)
    })
  })

  test('stays if the server goes away meanwhile, and can be tried once more', async () => {
    await start({ 'a.scm': '1', 'b.scm': '2' })
    await isListed('a.scm')
    site.isAway = (url) => url.endsWith('b.scm')
    await signIn()
    expect(await answer('Could not copy your files into your account', 'OK'))
      .toContain('All of them are still in this page')
    await hasStayed('a.scm', 'b.scm')

    site.isAway = () => false
    await signIn()
    await vi.waitFor(() => { expect(goToProject).toHaveBeenCalledOnce() })
    // What the first try copied is not there twice.
    expect(await inAccount()).toEqual({ 'a.scm': '1', 'b.scm': '2' })
  })

  test('stays if the browser forgets at once who has signed in', async () => {
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    // As it does without cookies.
    Object.defineProperty(site, 'user', { get: () => null, set: () => undefined })
    await signIn()
    expect(await answer('Could not copy your files into your account', 'OK'))
      .toContain('It may be set to block cookies.')
    await hasStayed('a.scm')
  })

  test('stays if the dialog is closed before all of it is done', async () => {
    await start({ 'a.scm': '1' })
    await isListed('a.scm')
    let finish: () => void = () => undefined
    const load = files.loadBytes.bind(files)
    const copying = vi.spyOn(files, 'loadBytes').mockImplementation(async (name) => {
      await new Promise<void>((resolve) => { finish = resolve })
      return load(name)
    })
    const dialog = await signIn()
    await vi.waitFor(() => { expect(copying).toHaveBeenCalled() })
    getByRole(dialog, 'button', { name: 'Keep working in this browser instead' }).click()
    finish()
    await hasStayed('a.scm')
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
