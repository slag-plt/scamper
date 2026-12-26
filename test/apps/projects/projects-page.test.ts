import {
  findAllByRole,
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

import ProjectsApp from '../../../src/app/projects/ProjectsApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { ideWith } from '../../../src/app/web/page-project'
import { shareLink } from '../../../src/app/web/share-link'
import { UnsavedEdits } from '../../../src/app/web/unsaved-edits'
import { getAccount, setAccount } from '../../../src/fs/account'
import { BROWSER_SCRATCH, BrowserProjects } from '../../../src/fs/browser-projects'
import type { Projects } from '../../../src/fs/projects'
import { OPFSFileSystem } from '../../../src/fs/opfs'
import { ServerProjects } from '../../../src/fs/server-projects'
import { required } from '../../dom'
import { BASE_URL, SCRATCH, USER } from '../../stubs/file-server'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../../stubs/opfs'
import { PASSWORD, Site } from '../../stubs/site'

// The page with the list of projects (#903), with the server's own routes at the other end
// of the one, and a browser's storage below the other.

const address = vi.hoisted(() => ({ leaveFor: vi.fn(), restart: vi.fn() }))
vi.mock('../../../src/app/web/page-project', async (original) => ({
  ...await original<object>(),
  leaveFor: address.leaveFor,
}))
vi.mock('../../../src/app/web/server-session', async (original) => ({
  ...await original<object>(),
  restart: address.restart,
}))

let site: Site
let locks: FakeLocks
let unmount: (() => void) | undefined

beforeEach(() => {
  installMemoryStorage()
  installStorage()
  locks = FakeLocks.install()
  site = Site.install()
})

afterEach(() => {
  unmount?.()
  unmount = undefined
  Connectivity.stop()
  setAccount(null)
  window.history.replaceState(null, '', '/')
  address.leaveFor.mockClear()
  address.restart.mockClear()
  vi.useRealTimers()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  FakeLocks.uninstall()
  uninstallStorage()
  uninstallMemoryStorage()
})

function openPage(query = '') {
  window.history.replaceState(null, '', `/projects.html${query}`)
  const page = mount(ProjectsApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
}

/** Opens the page, and waits until it has the projects. */
async function start(query = '') {
  openPage(query)
  await findByRole(document.body, 'table')
}

const links = () => queryAllByRole(document.body, 'link')
  .filter((link) => link.closest('table') !== null)
const names = () => links().map((link) => link.textContent)
const isListed = (...expected: string[]) =>
  vi.waitFor(() => { expect(names()).toEqual(expected) })
const status = () => getByRole(document.body, 'status').textContent
const says = (text: string) => vi.waitFor(() => { expect(document.body.textContent).toContain(text) })
const button = (name: string | RegExp) => getByRole(document.body, 'button', { name })

/** Opens the menu of the project `name`. @returns what is in it */
async function menuOf(name: string): Promise<string[]> {
  const opener = button(`Actions for ${name}`)
  opener.click()
  await vi.waitFor(() => { expect(opener.getAttribute('aria-expanded')).toBe('true') })
  return (await findAllByRole(document.body, 'menuitem')).map((item) => item.textContent)
}

/** Picks something in the menu of the project `name`. */
async function pick(name: string, label: string) {
  await menuOf(name)
  getByRole(document.body, 'menuitem', { name: label }).click()
}

/** Answers the dialog `title`, after typing something. @returns what it says */
async function answer(title: string | RegExp | undefined, confirm: string, typed?: string) {
  const dialog = await findByRole(document.body, 'dialog', { name: title })
  await vi.waitFor(() => { expect(dialog.hasAttribute('open')).toBe(true) })
  if (typed !== undefined) {
    fireEvent.input(getByRole(dialog, 'textbox'), { target: { value: typed } })
  }
  getByRole(dialog, 'button', { name: confirm }).click()
  return dialog.textContent
}

const write = async (projects: Projects, id: string, files: Record<string, string>) => {
  const { fs } = required(await projects.open(id), 'the project')
  for (const [name, text] of Object.entries(files)) await fs.saveFile(name, text)
}
const filesOf = async (projects: Projects, id: string) => {
  const { fs } = required(await projects.open(id), 'the project')
  const files = await fs.getFileList()
  return files.map(({ name }) => name).filter((name) => name !== '.project').sort()
}
const idOf = async (projects: Projects, name: string) =>
  required((await projects.list()).find((project) => project.name === name), name).id

// First, since what a page has found out about a server stays for all of this file.
test('without a server, there are only those in this browser', async () => {
  site.hasServer = false
  await start('?missing=gone')
  expect(links()[0].getAttribute('href')).toBe('index.html?project=scratch')
  expect(document.body.textContent).toContain('It may have been deleted, or be on another computer.')
  expect(queryByRole(document.body, 'button', { name: /sign in/i })).toBeNull()
})

/** Has calls of `method` wait. @returns what lets them go on, and how many have begun */
function holdBack<T extends object>(target: T, method: keyof T & string) {
  const original = target[method] as (...args: unknown[]) => Promise<unknown>
  const waiting: (() => void)[] = []
  const calls = { begun: 0 }
  vi.spyOn(target as Record<string, () => unknown>, method)
    .mockImplementation(async function (this: T, ...args: unknown[]) {
      calls.begun++
      await new Promise<void>((resolve) => { waiting.push(resolve) })
      return original.apply(this, args)
    })
  return { calls, goOn: () => { waiting.shift()?.() } }
}

/** @returns whether the browser asks before it leaves the page */
function asksToLeave(): boolean {
  const leaving = new Event('beforeunload', { cancelable: true })
  window.dispatchEvent(leaving)
  return leaving.defaultPrevented
}

describe.each([
  ['an account', () => new ServerProjects(BASE_URL), SCRATCH],
  ['this browser', () => new BrowserProjects(), BROWSER_SCRATCH],
] as const)('the projects of %s', (where, make, scratch) => {
  const isBrowser = where === 'this browser'
  let projects: Projects

  beforeEach(() => {
    site.user = isBrowser ? null : USER
    projects = make()
  })

  test('are listed, each with the way to it', async () => {
    const lab = await projects.create('Lab 3')
    await start()
    expect(names()).toEqual(['Scratch', 'Lab 3'])
    expect(links().map((link) => link.getAttribute('href')))
      .toEqual([`index.html?project=${scratch}`, `index.html?project=${lab}`])
    const [head, ...rows] = getAllByRole(document.body, 'row').map((row) => row.textContent)
    expect(head.includes('Who has it')).toBe(!isBrowser)
    expect(rows[1].includes('only you')).toBe(!isBrowser)
    expect(rows[1]).toContain('just now')
    expect(document.body.textContent.includes('in this browser only')).toBe(isBrowser)
  })

  test('of Scratch there is only one, which stays as it is', async () => {
    await start()
    expect(queryByRole(document.body, 'button', { name: 'Actions for Scratch' })).toBeNull()
  })

  test('are found by their names', async () => {
    await projects.create('Lab 3')
    await start()
    const search = getByRole(document.body, 'searchbox', { name: 'Search projects' })
    fireEvent.input(search, { target: { value: 'lab' } })
    await isListed('Lab 3')
    fireEvent.input(search, { target: { value: 'nothing' } })
    await says('No projects match.')
  })

  test('get another one, which opens', async () => {
    await start()
    button('New Project…').click()
    await answer('New project', 'Create', '  Lab 3 ')
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    const id = await idOf(projects, 'Lab 3')
    expect(address.leaveFor.mock.calls).toEqual([[`index.html?project=${id}`]])
    expect(await filesOf(projects, id)).toEqual([])
    expect(locks.names()).toEqual([])
  })

  test('do not get one without a name', async () => {
    await start()
    button('New Project…').click()
    await answer('New project', 'Create', ' ')
    expect(await answer(undefined, 'OK')).toContain('A project needs a name.')
    expect((await projects.list()).map(({ name }) => name)).toEqual(['Scratch'])
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test('can get another name', async () => {
    const id = await projects.create('Lab 3')
    await start()
    await pick('Lab 3', 'Rename…')
    await answer('Rename project', 'Rename', 'Lab 4')
    await isListed('Scratch', 'Lab 4')
    expect(status()).toBe('Lab 3 is now called Lab 4.')
    // No change is none.
    const rename = vi.spyOn(Object.getPrototypeOf(projects) as Projects, 'rename')
    await pick('Lab 4', 'Rename…')
    await answer('Rename project', 'Rename', ' Lab 4 ')
    await flushPromises()
    expect(rename).not.toHaveBeenCalled()
    expect(await idOf(projects, 'Lab 4')).toBe(id)
  })

  test('can be copied, with folders that are empty and without earlier versions', async () => {
    const lab = await projects.create('Lab 3')
    await write(projects, lab, { 'main.scm': '1', 'images/.folder': '', 'images/a.scm': '2' })
    const { history } = required(await projects.open(lab), 'the project')
    await history.record('main.scm', '1', new Date(), { force: true })
    await start()
    await pick('Lab 3', 'Make a Copy…')
    await answer('Copy project', 'Copy')
    await vi.waitFor(() => { expect(status()).toBe('Copied Lab 3 to Lab 3 copy.') })
    expect(names()).toContain('Lab 3 copy')
    expect(await filesOf(projects, await idOf(projects, 'Lab 3 copy')))
      .toEqual(['images/.folder', 'images/a.scm', 'main.scm'])
    expect((await projects.list()).map(({ name }) => name)).toContain('Lab 3')
  })

  test('can be put out of the way, and back', async () => {
    await projects.create('Lab 3')
    await start()
    await pick('Lab 3', 'Archive')
    await isListed('Scratch')
    expect(status()).toContain('Lab 3 is archived.')
    button('Show archived (1)').click()
    await isListed('Scratch', 'Lab 3')
    expect(getAllByRole(document.body, 'table')).toHaveLength(2)
    await pick('Lab 3', 'Unarchive')
    await vi.waitFor(() => { expect(getAllByRole(document.body, 'table')).toHaveLength(1) })
    expect(names()).toEqual(['Scratch', 'Lab 3'])
  })

  test('are only deleted if they are archived and their name is typed', async () => {
    const id = await projects.create('Lab 3')
    await start()
    expect(await menuOf('Lab 3')).toEqual(
      [...(isBrowser ? [] : ['Share…']), 'Rename…', 'Make a Copy…', 'Archive'])
    getByRole(document.body, 'menuitem', { name: 'Archive' }).click()
    await isListed('Scratch')
    button('Show archived (1)').click()
    await isListed('Scratch', 'Lab 3')

    await pick('Lab 3', 'Delete…')
    expect((await findByRole(document.body, 'button', { name: 'Delete for Good' })).className)
      .toContain('danger')
    await answer('Delete Lab 3 for good?', 'Delete for Good', 'lab')
    expect(await answer(undefined, 'OK')).toContain('Lab 3 was not deleted')
    expect(await projects.open(id)).toBeDefined()

    await pick('Lab 3', 'Delete…')
    await answer('Delete Lab 3 for good?', 'Delete for Good', ' Lab 3')
    await isListed('Scratch')
    expect(status()).toBe('Deleted Lab 3.')
    expect(await projects.open(id)).toBeUndefined()
    // Not lost with the row that had it.
    await vi.waitFor(() => { expect(document.activeElement).toBe(button('New Project…')) })
  })

  test('are listed again when someone comes back to the page', async () => {
    await start()
    await projects.create('Lab 3')
    window.dispatchEvent(new Event('focus'))
    await isListed('Scratch', 'Lab 3')
    await projects.create('Lab 4')
    window.dispatchEvent(new PageTransitionEvent('pageshow', { persisted: true }))
    await vi.waitFor(() => { expect(names()).toContain('Lab 4') })
  })

  test('say why something could not be done', async () => {
    const id = await projects.create('Lab 3')
    await start()
    // As in another tab.
    await projects.remove(id)
    await pick('Lab 3', 'Rename…')
    await answer('Rename project', 'Rename', 'Lab 4')
    await answer('Renaming Lab 3 did not work', 'OK')
    await isListed('Scratch')
    expect(status()).toBe('')
  })

  test('are copied only if they are still there', async () => {
    const id = await projects.create('Lab 3')
    await start()
    await projects.remove(id)
    await pick('Lab 3', 'Make a Copy…')
    await answer('Copy project', 'Copy')
    const dialog = await findByRole(document.body, 'dialog', { name: 'Copying Lab 3 did not work' })
    await isListed('Scratch')
    // Not behind the message.
    expect(document.activeElement).not.toBe(button('New Project…'))
    expect(dialog.textContent).toContain('any more')
    getByRole(dialog, 'button', { name: 'OK' }).click()
    await vi.waitFor(() => { expect(document.activeElement).toBe(button('New Project…')) })
  })

  test('are searched with the archived ones', async () => {
    await projects.setArchived(await projects.create('Lab 3'), true)
    await start()
    fireEvent.input(getByRole(document.body, 'searchbox'), { target: { value: 'lab' } })
    await isListed()
    expect(document.body.textContent).not.toContain('No projects match.')
    button('Show archived (1)').click()
    await isListed('Lab 3')
  })

  test('leave the focus where it is, unless its row is gone', async () => {
    await projects.create('Lab 3')
    await projects.create('Lab 4')
    await start()
    // The menu gives it back to the button that opened it, also if it was open before.
    await menuOf('Lab 3')
    await menuOf('Lab 4')
    expect(getAllByRole(document.body, 'menu')).toHaveLength(1)
    fireEvent.keyDown(getAllByRole(document.body, 'menuitem')[0], { key: 'Escape' })
    await vi.waitFor(() => {
      expect(document.activeElement).toBe(button('Actions for Lab 4'))
    })
    // Its button closes it as well.
    await menuOf('Lab 4')
    button('Actions for Lab 4').click()
    await vi.waitFor(() => { expect(queryByRole(document.body, 'menu')).toBeNull() })
    getByRole(document.body, 'searchbox').focus()
    await pick('Lab 3', 'Archive')
    getByRole(document.body, 'searchbox').focus()
    await vi.waitFor(() => { expect(names()).not.toContain('Lab 3') })
    await new Promise((resolve) => { setTimeout(resolve, 20) })
    expect(document.activeElement).toBe(getByRole(document.body, 'searchbox'))
  })

  test('lead to the one that the IDE did not find, if it is there now', async () => {
    const id = await projects.create('Lab 3')
    openPage(`?missing=${id}`)
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    expect(address.leaveFor.mock.calls).toEqual([[`index.html?project=${id}`, 'replace']])
  })
})

describe('the projects in this browser', () => {
  beforeEach(() => { site.user = null })

  test('do not change while a tab has one of them open', async () => {
    const projects = new BrowserProjects()
    await projects.create('Lab 3')
    const close = locks.hold('scamper-single-instance')
    await start()
    await pick('Lab 3', 'Archive')
    expect(await answer('Archiving Lab 3 did not work', 'OK')).toContain('open in another tab')
    expect(names()).toEqual(['Scratch', 'Lab 3'])
    close()
    await pick('Lab 3', 'Archive')
    await isListed('Scratch')
  })

  test('are locked while they change, so that no tab opens one', async () => {
    const held: string[][] = []
    const archive = vi.spyOn(BrowserProjects.prototype, 'setArchived')
      .mockImplementation(() => { held.push(locks.names()); return Promise.resolve() })
    await new BrowserProjects().create('Lab 3')
    await start()
    await pick('Lab 3', 'Archive')
    await vi.waitFor(() => { expect(status()).toContain('is archived') })
    expect(archive).toHaveBeenCalledOnce()
    expect([held, locks.names()]).toEqual([[['scamper-single-instance']], []])
  })

  test('change one after the other, and not while the page goes away', async () => {
    const projects = new BrowserProjects()
    await projects.create('Lab 3')
    await projects.create('Lab 4')
    await start()
    const { calls, goOn } = holdBack(BrowserProjects.prototype, 'setArchived')
    expect(asksToLeave()).toBe(false)
    await pick('Lab 3', 'Archive')
    await pick('Lab 4', 'Archive')
    await new Promise((resolve) => { setTimeout(resolve, 20) })
    expect(status()).toBe('Archiving Lab 3…')
    // The first would free the lock of the second.
    expect([calls.begun, locks.names()]).toEqual([1, ['scamper-single-instance']])
    expect(asksToLeave()).toBe(true)
    window.dispatchEvent(new StorageEvent('storage', { key: 'scamper-account-changed', newValue: '1' }))
    goOn()
    await vi.waitFor(() => { expect(calls.begun).toBe(2) })
    expect(address.restart).not.toHaveBeenCalled()
    goOn()
    await vi.waitFor(() => { expect(address.restart).toHaveBeenCalledOnce() })
    expect(asksToLeave()).toBe(false)
  })

  test('do not look whole if a copy breaks off', async () => {
    const projects = new BrowserProjects()
    const lab = await projects.create('Lab 3')
    await write(projects, lab, { 'a.scm': '1', 'b.scm': '2' })
    const { calls, goOn } = holdBack(OPFSFileSystem.prototype, 'saveBytes')
    void projects.create('Lab 3 copy', { project: lab, folder: '', names: ['a.scm', 'b.scm'] })
    await vi.waitFor(() => { expect(calls.begun).toBe(1) })
    goOn()
    await vi.waitFor(() => { expect(calls.begun).toBe(2) })
    // As if the page was closed now.
    expect((await projects.list()).map(({ name }) => name).sort())
      .toEqual(['Lab 3', 'Scratch', 'Unnamed project'])
  })

  test('are not said to be impossible once they were listed', async () => {
    await start()
    const list = vi.spyOn(BrowserProjects.prototype, 'list').mockRejectedValue(new Error('gone'))
    window.dispatchEvent(new Event('focus'))
    await says('Scamper cannot list your projects. (gone)')
    expect(names()).toEqual(['Scratch'])
    list.mockRestore()
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => { expect(document.body.textContent).not.toContain('cannot list') })
  })

  test('are not there where a browser keeps no files, and one can sign in', async () => {
    uninstallStorage()
    openPage('?missing=gone')
    await says('Scamper cannot keep projects in this browser')
    expect(button('Sign in')).toBeDefined()
    expect(document.body.textContent).toContain('If it is in your account')
    installStorage()
  })
})

test('the projects of an account change although a tab has those in the browser open', async () => {
  await new ServerProjects(BASE_URL).create('Lab 3')
  locks.hold('scamper-single-instance')
  await start()
  await pick('Lab 3', 'Archive')
  await isListed('Scratch')
})

test('on a server without accounts, everyone has the same projects', async () => {
  site.hasAccounts = false
  await start()
  expect(links()[0].getAttribute('href')).toBe(`index.html?project=${SCRATCH}`)
  expect(queryByRole(document.body, 'button', { name: /sign (in|out)/i })).toBeNull()
})

describe('a project of a lab', () => {
  let lab: string
  let link: string

  beforeEach(async () => {
    const { projects: { instructors }, labs } = site.stores
    for (const id of ['Hart', USER]) instructors.add(id)
    const made = required(await labs.create('Hart', 'Lab 3', null), 'the lab')
    ;({ id: lab } = made)
    link = made.link ?? ''
  })

  test('says which instructors see it', async () => {
    await site.stores.labs.start(USER, link)
    await start()
    expect(getAllByRole(document.body, 'row')[2].textContent).toContain('Lab 3, seen by Hart')
  })

  test('is only for looking after for an instructor who has it by a link too', async () => {
    const { labs, shares } = site.stores
    const { id } = required(await labs.start('Ben', link), 'the project')
    await labs.addStaff(lab, USER)
    await shares.addLink(id, 'view')
    await shares.follow(USER, (await shares.sharingOf(id)).links.view ?? '')
    await start()
    expect(await menuOf('Lab 3')).toEqual(['Make a Copy…', 'Archive', 'Leave…'])
    getByRole(document.body, 'menuitem', { name: 'Leave…' }).click()
    expect(await answer('Leave Lab 3?', 'Leave')).toContain('You still see it in your lab.')
    await isListed('Scratch')
    expect(await site.stores.projects.roleOf(USER, id)).toBe('instructor')
  })

  test('is found by its instructor after signing in, and only by them', async () => {
    const { labs } = site.stores
    const { id } = required(await labs.start('Ben', link), 'the project')
    await start(`?missing=${id}`)
    expect(address.leaveFor).not.toHaveBeenCalled()
    await labs.addStaff(lab, USER)
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => {
      expect(address.leaveFor).toHaveBeenCalledWith(`index.html?project=${id}`, 'replace')
    })
  })
})

describe('a project of someone else', () => {
  /** Has Ben share a project with whoever is signed in. */
  async function share(access: 'edit' | 'view') {
    const { projects, shares, files } = site.stores
    await projects.create({ id: 'bens', ownerId: 'Ben', name: 'Lab 3' })
    await files.write('bens', 'main.scm', new TextEncoder().encode('1'))
    await shares.addLink('bens', access)
    const { links: { [access]: link } } = await shares.sharingOf('bens')
    await shares.follow(USER, required(link, 'the link'))
  }

  test('says whose it is, and offers what one may do', async () => {
    await share('view')
    await start()
    expect(getAllByRole(document.body, 'row')[2].textContent).toContain('from Ben, view only')
    expect(await menuOf('Lab 3')).toEqual(['Make a Copy…', 'Archive', 'Leave…'])
    getByRole(document.body, 'menuitem', { name: 'Archive' }).click()
    await isListed('Scratch')
    button('Show archived (1)').click()
    await isListed('Scratch', 'Lab 3')
    expect(await menuOf('Lab 3')).toEqual(['Unarchive', 'Make a Copy…', 'Leave…'])
  })

  test('can be left, and is still there for its owner', async () => {
    await share('edit')
    await start()
    await pick('Lab 3', 'Leave…')
    await answer('Leave Lab 3?', 'Cancel')
    await flushPromises()
    expect(await site.stores.projects.roleOf(USER, 'bens')).toBe('edit')
    await pick('Lab 3', 'Leave…')
    expect(await answer('Leave Lab 3?', 'Leave')).toContain('Ben keeps it')
    await isListed('Scratch')
    expect(status()).toBe('You have left Lab 3.')
    expect(await site.stores.projects.roleOf('Ben', 'bens')).toBe('owner')
  })

  test('can be copied by those who may only look at it', async () => {
    await share('view')
    await start()
    await pick('Lab 3', 'Make a Copy…')
    await answer('Copy project', 'Copy', 'Mine')
    await vi.waitFor(() => { expect(names()).toContain('Mine') })
    const projects = new ServerProjects(BASE_URL)
    expect(await filesOf(projects, await idOf(projects, 'Mine'))).toEqual(['main.scm'])
  })

  test('is not deleted while others have it', async () => {
    const { projects, shares } = site.stores
    const id = await new ServerProjects(BASE_URL).create('Lab 3')
    await shares.addLink(id, 'edit')
    const { links: { edit } } = await shares.sharingOf(id)
    await shares.follow('Ben', required(edit, 'the link'))
    await projects.setArchived(USER, id, true)
    await start()
    button('Show archived (1)').click()
    await isListed('Scratch', 'Lab 3')
    await pick('Lab 3', 'Delete…')
    expect(await answer('Others have Lab 3', 'Stop Sharing…'))
      .toContain('Ben would lose this project')

    const dialog = await findByRole(document.body, 'dialog', { name: 'Share Lab 3' })
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Ben can edit') })
    expect(queryByRole(document.body, 'dialog', { name: 'Delete Lab 3 for good?' })).toBeNull()
    await shares.follow('Cleo', required(edit, 'the link'))
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Cleo can edit') })
    getByRole(dialog, 'button', { name: 'Stop sharing' }).click()
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Nobody but you yet.') })
    // Also in the list behind it, and so for deleting the project.
    await vi.waitFor(() => {
      expect(getAllByRole(document.body, 'row').at(-1)?.textContent).toContain('only you')
    })
    getByRole(dialog, 'button', { name: 'Done' }).click()
    await pick('Lab 3', 'Delete…')
    await answer('Delete Lab 3 for good?', 'Delete for Good', 'Lab 3')
    await isListed('Scratch')
  })
})

describe('the link to a project', () => {
  let link: string

  beforeEach(async () => {
    const { projects, shares } = site.stores
    await projects.create({ id: 'bens', ownerId: 'Ben', name: 'Lab 3' })
    await shares.addLink('bens', 'edit')
    link = required((await shares.sharingOf('bens')).links.edit, 'the link')
    // As the dialog has it, for whoever is to copy it.
    link = new URL(shareLink(link)).search
  })

  const banner = () => getByRole(document.body, 'alert').textContent

  test('opens the project, and the back button does not lead here again', async () => {
    openPage(link)
    await vi.waitFor(() => {
      expect(address.leaveFor.mock.calls).toEqual([[ideWith('bens'), 'replace']])
    })
    expect(await site.stores.projects.roleOf(USER, 'bens')).toBe('edit')
  })

  test('says so if it has ended, and is not followed again', async () => {
    await site.stores.shares.removeLink('bens', 'edit')
    await start(link)
    expect(banner()).toContain('does not lead to a project any more')
    expect(window.location.search).toBe('')
    await isListed('Scratch')
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test('has someone sign in first, and is still there after that', async () => {
    site.user = null
    await start(link)
    const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    expect(dialog.textContent).toContain('Sign in to open the project that is shared with you.')
    fireEvent.input(getByLabelText(dialog, 'Email'), { target: { value: 'ada@example.edu' } })
    fireEvent.input(getByLabelText(dialog, 'Password'), { target: { value: PASSWORD } })
    getByRole(dialog, 'button', { name: 'Sign in' }).click()
    await vi.waitFor(() => { expect(address.restart.mock.calls).toEqual([[true]]) })
    expect(window.location.search).toBe(link)
  })

  test('asks to sign in only once, but says how', async () => {
    site.user = null
    await start(link)
    const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    getByRole(dialog, 'button', { name: 'Keep working in this browser instead' }).click()
    window.dispatchEvent(new Event('focus'))
    await flushPromises()
    expect(queryByRole(document.body, 'dialog')).toBeNull()
    expect(banner()).toContain('Someone shares a project with you.')
    getByRole(getByRole(document.body, 'alert'), 'button', { name: 'Sign in' }).click()
    await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
  })

  test('is followed once the server is back', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = (url) => url.endsWith('/join')
    openPage(link)
    await says('The server does not answer at the moment.')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
  })

  test('is followed once the server is back, also if it took it without answering', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = (url) => url.endsWith('/join')
    site.isSilent = true
    let giveUp = () => { /* until it is asked */ }
    vi.spyOn(AbortSignal, 'timeout').mockImplementation(() => {
      const controller = new AbortController()
      giveUp = () => { controller.abort() }
      return controller.signal
    })
    openPage(link)
    await vi.advanceTimersByTimeAsync(0)
    giveUp()
    await says('The server does not answer at the moment.')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
  })

  test('says why it cannot be followed, and is once the page is looked at again', async () => {
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string | URL, init?: RequestInit) => `${input}`.endsWith('/join')
      ? Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 }))
      : respond(input, init))
    await start(link)
    expect(banner()).toContain('could not open the project that is shared with you. (It broke)')
    await isListed('Scratch')
    vi.stubGlobal('fetch', respond)
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
  })

  test('does not ask whoever has chosen the projects in this browser to sign in', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = (url) => url.endsWith('/join')
    openPage(link)
    await says('The server does not answer at the moment.')
    button('Show the projects in this browser instead').click()
    await says('These projects are in this browser only')
    await vi.advanceTimersByTimeAsync(10_000)
    window.dispatchEvent(new Event('focus'))
    await vi.advanceTimersByTimeAsync(0)
    expect(document.querySelector('dialog[open]')).toBeNull()
    expect(banner()).toContain('Someone shares a project with you.')
  })
})

describe('while the server is away', () => {
  beforeEach(() => {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = () => true
  })

  test('the page says so and keeps trying', async () => {
    openPage()
    await says('The server does not answer at the moment.')
    expect(queryByRole(document.body, 'table')).toBeNull()
    await vi.advanceTimersByTimeAsync(10_000)
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await isListed('Scratch')
    expect(links()[0].getAttribute('href')).toContain(SCRATCH)
    expect(document.body.textContent).not.toContain('does not answer')
  })

  test('one can have the projects in this browser, for good', async () => {
    await new BrowserProjects().create('Lab 3')
    openPage()
    await says('The server does not answer at the moment.')
    button('Show the projects in this browser instead').click()
    await isListed('Scratch', 'Lab 3')
    expect(document.body.textContent).not.toContain('does not answer')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(10_000)
    window.dispatchEvent(new Event('focus'))
    await vi.advanceTimersByTimeAsync(0)
    expect(names()).toEqual(['Scratch', 'Lab 3'])
  })

  test('also if it still says who is signed in', async () => {
    await new BrowserProjects().create('Lab 3')
    site.isAway = (url) => url.endsWith('/projects')
    locks.hold('scamper-single-instance')
    openPage()
    await says('The server does not answer at the moment.')
    button('Show the projects in this browser instead').click()
    await isListed('Scratch', 'Lab 3')
    expect(document.body.textContent).toContain('in this browser only')
    expect(document.body.textContent).not.toContain('Who has it')
    expect(button('Sign in')).toBeDefined()
    expect(getAccount()).toBeNull()
    vi.useRealTimers()
    await pick('Lab 3', 'Archive')
    expect(await answer('Archiving Lab 3 did not work', 'OK')).toContain('open in another tab')
  })

  test('also if the list comes right after that', async () => {
    site.isAway = (url) => url.endsWith('/projects')
    openPage()
    await says('The server does not answer at the moment.')
    site.isAway = () => false
    const { calls, goOn } = holdBack(ServerProjects.prototype, 'list')
    await vi.advanceTimersByTimeAsync(3000)
    expect(calls.begun).toBe(1)
    button('Show the projects in this browser instead').click()
    await isListed('Scratch')
    goOn()
    await vi.advanceTimersByTimeAsync(10_000)
    // That of the account begins the same.
    expect(links()[0].getAttribute('href')).toBe(ideWith(BROWSER_SCRATCH))
  })

  test('also if the server answers right after that', async () => {
    openPage()
    await says('The server does not answer at the moment.')
    site.isAway = () => false
    const { fetch } = globalThis
    let answerAll = () => { /* below */ }
    const answers = new Promise<void>((resolve) => { answerAll = resolve })
    vi.stubGlobal('fetch', async (...request: Parameters<typeof fetch>) => {
      await answers
      return fetch(...request)
    })
    await vi.advanceTimersByTimeAsync(3000)
    button('Show the projects in this browser instead').click()
    await isListed('Scratch')
    answerAll()
    await vi.advanceTimersByTimeAsync(10_000)
    expect(links()[0].getAttribute('href')).toContain(`=${BROWSER_SCRATCH}`)
    expect(document.body.textContent).toContain('in this browser only')
  })

  test('also if the server takes requests without ever answering', async () => {
    site.isSilent = true
    let giveUp = () => { /* until it is asked */ }
    vi.spyOn(AbortSignal, 'timeout').mockImplementation(() => {
      const controller = new AbortController()
      giveUp = () => { controller.abort() }
      return controller.signal
    })
    openPage()
    await vi.advanceTimersByTimeAsync(0)
    giveUp()
    await says('The server does not answer at the moment.')
    await vi.advanceTimersByTimeAsync(3000)
    // It is asked again right now.
    button('Show the projects in this browser instead').click()
    await isListed('Scratch')
    site.isAway = () => false
    giveUp()
    await vi.advanceTimersByTimeAsync(10_000)
    expect(links()[0].getAttribute('href')).toContain(BROWSER_SCRATCH)
    expect(document.body.textContent).not.toContain('does not answer')
  })

  test('the list stays, and says that it may be old', async () => {
    site.isAway = () => false
    await start()
    site.isAway = () => true
    window.dispatchEvent(new Event('focus'))
    await says('The server does not answer at the moment.')
    expect(names()).toEqual(['Scratch'])
    expect(queryByRole(document.body, 'button', { name: /in this browser instead/ })).toBeNull()
    site.isAway = () => false
    await new ServerProjects(BASE_URL).create('Lab 3')
    await vi.advanceTimersByTimeAsync(3000)
    await isListed('Scratch', 'Lab 3')
  })
})

describe('signing in and out', () => {
  const signIn = async (password: string) => {
    const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    fireEvent.input(getByRole(dialog, 'textbox', { name: 'Email' }), { target: { value: 'a@b.edu' } })
    fireEvent.input(required(dialog.querySelector('[type=password]'), 'the password'), {
      target: { value: password },
    })
    fireEvent.submit(required(dialog.querySelector('form'), 'the form'))
    return dialog
  }

  test('someone signs in, and the page starts again', async () => {
    site.user = null
    await start('?missing=gone')
    expect(document.body.textContent).toContain('If it is in your account')
    // Or does not.
    button('sign in').click()
    ;(await findByRole(document.body, 'button', { name: /^Keep working in this browser/ })).click()
    await flushPromises()
    expect(address.restart).not.toHaveBeenCalled()
    button('sign in').click()
    const dialog = await signIn('wrong')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Wrong password') })
    expect(address.restart).not.toHaveBeenCalled()
    // Going to another window for the right one does not end the message.
    const list = vi.spyOn(BrowserProjects.prototype, 'list')
    window.dispatchEvent(new Event('focus'))
    expect(list).not.toHaveBeenCalled()
    await signIn(PASSWORD)
    await vi.waitFor(() => { expect(address.restart.mock.calls).toEqual([[true]]) })
    expect(localStorage.getItem('scamper-account-changed')).not.toBeNull()
  })

  test('someone signed in can leave during a change, which the server completes', async () => {
    await new ServerProjects(BASE_URL).create('Lab 3')
    await start()
    const { calls, goOn } = holdBack(ServerProjects.prototype, 'setArchived')
    await pick('Lab 3', 'Archive')
    await vi.waitFor(() => { expect(calls.begun).toBe(1) })
    expect(asksToLeave()).toBe(false)
    goOn()
    await isListed('Scratch')
  })

  test('someone signed in is told if the project is in this browser', async () => {
    const id = await new BrowserProjects().create('Lab 3')
    await start(`?missing=${id}`)
    expect(document.body.textContent).toContain('is in this browser, and not in your account')
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test('a server that fails says why', async () => {
    vi.spyOn(ServerProjects.prototype, 'list').mockRejectedValue(new Error('It broke'))
    openPage()
    await says('Scamper cannot list your projects. (It broke)')
  })

  test('someone signed in is offered what is in this browser', async () => {
    const here = new BrowserProjects()
    await write(here, await here.create('Lab 3'), { 'main.scm': '1' })
    const respond = globalThis.fetch
    const shown: (string | null)[] = []
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => {
      if (init?.method === 'PUT') shown.push(status())
      return respond(input, init)
    })
    await start()
    const question = await answer('Copy your files into your account?', 'Copy')
    expect(question).toContain('the project Lab 3')
    await findByRole(document.body, 'dialog', { name: 'Copied your files' })
    expect([...shown, status()]).toEqual(['Copying your files…', ''])
    await answer('Copied your files', 'OK')
    await isListed('Scratch', 'Lab 3')
    const there = new ServerProjects(BASE_URL)
    expect(await filesOf(there, await idOf(there, 'Lab 3'))).toEqual(['main.scm'])
  })

  test('a copy that breaks off is reported, listed, and offered once for each visit', async () => {
    const here = new BrowserProjects()
    await write(here, await here.create('Lab 3'), { 'a.scm': '1', 'b.scm': '2' })
    const respond = globalThis.fetch
    let saved = 0
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
      init?.method === 'PUT' && ++saved > 1
        ? Promise.reject(new TypeError('away'))
        : respond(input, init))
    await start()
    await answer('Copy your files into your account?', 'Copy')
    await answer('Copying your files did not work', 'OK')
    await isListed('Scratch', 'Lab 3')

    unmount?.()
    document.body.innerHTML = ''
    await start()
    expect(await answer('Copy your files into your account?', 'Not now')).toContain('broke off')
    const lists = vi.spyOn(ServerProjects.prototype, 'list')
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => { expect(lists).toHaveBeenCalled() })
    await new Promise((resolve) => { setTimeout(resolve, 50) })
    expect(document.querySelector('dialog[open]')).toBeNull()
  })

  test('whoever is signed in does not have a project that is not theirs', async () => {
    await start('?missing=gone')
    expect(document.body.textContent).toContain('be in another account')
    expect(document.body.textContent).toContain('Ada')
  })

  test('someone signs out', async () => {
    await start()
    button('Sign out').click()
    await vi.waitFor(() => { expect(address.leaveFor.mock.calls).toEqual([['projects.html']]) })
    expect(site.user).toBeNull()
    expect(localStorage.getItem('scamper-account-changed')).not.toBeNull()
  })

  test('nobody signs out without a question while a tab has edits', async () => {
    new UnsavedEdits(USER, '1').keep({ filename: 'lab.scm', contents: '1', seen: [] })
    await start()
    button('Sign out').click()
    expect(await answer('Sign out before everything is saved?', 'Cancel')).toContain('lab.scm')
    expect([site.user, address.leaveFor.mock.calls]).toEqual([USER, []])
    button('Sign out').click()
    await answer('Sign out before everything is saved?', 'Sign out')
    await vi.waitFor(() => { expect(site.user).toBeNull() })
  })

  test('the page starts again if that happens in another tab', async () => {
    await start()
    window.dispatchEvent(new StorageEvent('storage', { key: 'scamper-account-changed', newValue: '1' }))
    await vi.waitFor(() => { expect(address.restart.mock.calls).toEqual([[true]]) })
  })

  test.each([
    ['the list', () => Promise.resolve(window.dispatchEvent(new Event('focus')))],
    ['a change', () => {
      button('New Project…').click()
      return answer('New project', 'Create', 'Lab 3')
    }],
  ])('a session that has ended is noticed by %s', async (_, ask) => {
    await start()
    site.hasForgotten = true
    await ask()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    expect(dialog.textContent).toContain('Your session ended.')
    // Which is all that it says, and it goes nowhere.
    expect(document.querySelectorAll('dialog[open]')).toHaveLength(1)
    expect([address.restart.mock.calls, address.leaveFor.mock.calls]).toEqual([[], []])
    getByRole(dialog, 'button', { name: 'Keep working in this browser instead' }).click()
    await vi.waitFor(() => { expect(address.restart.mock.calls).toEqual([[true]]) })
  })
})
