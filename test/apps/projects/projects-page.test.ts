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

import ProjectsApp from '../../../src/app/projects/ProjectsApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { ideWith } from '../../../src/app/web/page-project'
import { labLink, shareLink } from '../../../src/app/web/share-link'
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
import { answer, button, menuOf, pick, says, status } from '../page'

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

  test('get another one also before the page knows where they are', async () => {
    const { fetch } = globalThis
    let answerAll = () => { /* below */ }
    const answers = new Promise<void>((resolve) => { answerAll = resolve })
    vi.stubGlobal('fetch', async (...request: Parameters<typeof fetch>) => {
      await answers
      return fetch(...request)
    })
    openPage()
    button('New Project…').click()
    await answer('New project', 'Create', 'Lab 3')
    await says('Creating Lab 3…')
    expect(address.leaveFor).not.toHaveBeenCalled()
    answerAll()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    expect(address.leaveFor.mock.calls).toEqual([[ideWith(await idOf(projects, 'Lab 3'))]])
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
    expect(await answer(undefined, 'OK')).toContain('Nothing was deleted')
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
    await says('Scamper cannot keep files in this browser')
    await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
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
  expect(queryByRole(document.body, 'button', { name: /sign (in|out)|password/i })).toBeNull()
})

/** Has Hart make a lab. @returns its id, and the part of its link that the page reads */
async function makeLab(name = 'Lab 3') {
  site.stores.projects.instructors.add('hart')
  const { id, link } = required(await site.stores.labs.create('hart', name, null), 'the lab')
  return { id, secret: link ?? '', query: new URL(labLink(link ?? '')).search }
}

describe('a project of a lab', () => {
  let lab: string
  let link: string

  beforeEach(async () => {
    ({ id: lab, secret: link } = await makeLab())
    site.stores.projects.instructors.add(USER)
  })

  test('says which instructors see it', async () => {
    await site.stores.labs.start(USER, link)
    await start()
    expect(getAllByRole(document.body, 'row')[2].textContent).toContain('Lab 3, seen by hart')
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

  // They see it without joining, but the link is to join it.
  test('is joined by an instructor only once', async () => {
    const { labs, shares } = site.stores
    const { id } = required(await labs.start('Ben', link), 'the project')
    await labs.addStaff(lab, USER)
    await shares.addLink(id, 'view')
    const { links: { view } } = await shares.sharingOf(id)
    const { search } = new URL(shareLink(view ?? ''))
    openPage(search)
    ;(await findByRole(document.body, 'button', { name: 'Join' })).click()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledTimes(1) })
    unmount?.()
    openPage(search)
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledTimes(2) })
    expect(queryByRole(document.body, 'button', { name: 'Join' })).toBeNull()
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

describe('the link of a lab', () => {
  const panel = (name = 'Lab 3') => findByRole(document.body, 'region', { name })
  const rolesIn = async (id: string) =>
    [await site.stores.projects.roleOf(USER, id), await site.stores.projects.roleOf('hart', id)]

  test('says who will see it, and gives one a project of one\'s own', async () => {
    const { id, query } = await makeLab()
    site.stores.projects.instructors.add('sam')
    await site.stores.labs.addStaff(id, 'sam')
    await start(query)
    const { textContent } = await panel()
    expect(textContent).toContain('From hart.')
    expect(textContent).toContain('hart and sam can see it as you type, and can edit it.')
    expect(textContent).toContain('one of you starts, and shares the project with the other.')
    button('Start').click()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledOnce() })
    const [{ id: made }] = (await site.stores.projects.list(USER)).filter((one) => !one.isScratch)
    expect(address.leaveFor).toHaveBeenCalledWith(ideWith(made))
    expect(await rolesIn(made)).toEqual(['owner', 'instructor'])
  })

  test('leads to the project once one has started', async () => {
    const { secret, query } = await makeLab()
    const { id } = required(await site.stores.labs.start(USER, secret), 'the project')
    await site.stores.projects.rename(id, 'Mine')
    await start(query)
    expect((await panel()).textContent).toContain('You started this lab. Your project of it is called Mine.')
    expect(getByRole(await panel(), 'link', { name: 'Open' }).getAttribute('href')).toBe(ideWith(id))
    expect(queryByRole(document.body, 'button', { name: /^Start/ })).toBeNull()
  })

  test('leads to that of a partner, or to one of one\'s own', async () => {
    const { secret, query } = await makeLab()
    const { id } = required(await site.stores.labs.start('Ben', secret), 'the project')
    await site.stores.shares.addLink(id, 'edit')
    const { links: { edit } } = await site.stores.shares.sharingOf(id)
    await site.stores.shares.follow(USER, edit ?? '')
    await start(query)
    const { textContent } = await panel()
    expect(textContent).toContain('in a partner\'s project, which is called Lab 3.')
    expect(textContent).not.toContain('With a partner:')
    expect(getByRole(await panel(), 'link', { name: 'Open' }).getAttribute('href')).toBe(ideWith(id))
    button('Start one of my own').click()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledOnce() })
    const all = await site.stores.projects.list(USER)
    expect(all.map(({ role }) => role).sort()).toEqual(['edit', 'owner', 'owner'])

    // From then on it leads to both, which have the same name.
    window.dispatchEvent(new Event('focus'))
    const theirs = await findByRole(await panel(), 'link', { name: 'Open the partner\'s' })
    expect(theirs.getAttribute('href')).toBe(ideWith(id))
    const own = required(all.find((one) => one.role === 'owner' && !one.isScratch), 'their own')
    expect(getByRole(await panel(), 'link', { name: 'Open' }).getAttribute('href'))
      .toBe(ideWith(own.id))
  })

  test('names every instructor who will see it', async () => {
    const { id, query } = await makeLab()
    for (const who of ['ann', 'ben', 'cleo', 'dan']) {
      site.stores.projects.instructors.add(who)
      await site.stores.labs.addStaff(id, who)
    }
    await start(query)
    expect((await panel()).textContent).toContain('hart, ann, ben, cleo, and dan can see it')
  })

  test('leads nowhere from the moment that it ends', async () => {
    const { id, query } = await makeLab()
    await start(query)
    await panel()
    await site.stores.labs.endLink(id)
    button('Start').click()
    expect(await answer('Starting Lab 3 did not work', 'OK')).toContain('That link leads nowhere')
    await says('This link does not lead to a lab any more.')
    expect(queryByRole(document.body, 'region', { name: 'Lab 3' })).toBeNull()
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test('says so if it has ended, and shows the list', async () => {
    const { id, secret, query } = await makeLab()
    await site.stores.labs.start(USER, secret)
    await site.stores.labs.endLink(id)
    await start(query)
    await says('This link does not lead to a lab any more. If you started the lab, your project is')
    await vi.waitFor(() => { expect(names().sort()).toEqual(['Lab 3', 'Scratch']) })
  })

  test('has someone sign in first', async () => {
    const { query } = await makeLab()
    site.user = null
    await start(query)
    const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    expect(dialog.textContent).toContain('Sign in to start the lab.')
    getByRole(dialog, 'button', { name: 'Not now' }).click()
    await says('This is a link to a lab. Sign in')
    expect(document.body.textContent).not.toContain('Sign in for those in your account.')
    expect(window.location.search).toBe(query)
  })

  test('says that it takes a server, if that cannot be reached', async () => {
    const { query } = await makeLab()
    vi.spyOn(console, 'warn').mockReturnValue()
    site.isAway = (url) => !url.endsWith('/config.json')
    openPage(query)
    await says('The server does not answer at the moment.')
    expect(document.body.textContent).not.toContain('lab')
    button('Show the projects in this browser instead').click()
    await says('This is a link to a lab, but Scamper cannot reach a server that has it.')
  })

  test('waits for the server to start', async () => {
    const { query } = await makeLab()
    vi.spyOn(console, 'warn').mockReturnValue()
    await start(query)
    await panel()
    site.isAway = () => true
    window.dispatchEvent(new Event('focus'))
    button('Start').focus()
    await vi.waitFor(() => { expect(button('Start').getAttribute('aria-disabled')).toBe('true') })
    button('Start').click()
    await flushPromises()
    expect(queryByRole(document.body, 'dialog', { name: 'Starting Lab 3 did not work' })).toBeNull()
    site.isAway = () => false
    await vi.waitFor(() => { expect(button('Start').getAttribute('aria-disabled')).toBe('false') },
      { timeout: 5000 })
    expect(document.activeElement).toBe(button('Start'))
  })

  test('is asked about again if there is no answer', async () => {
    const { query } = await makeLab()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = (url) => url.endsWith('/labs/link')
    site.isSilent = true
    let giveUp = () => { /* until it is asked */ }
    vi.spyOn(AbortSignal, 'timeout').mockImplementation(() => {
      const controller = new AbortController()
      giveUp = () => { controller.abort() }
      return controller.signal
    })
    openPage(query)
    await vi.advanceTimersByTimeAsync(0)
    giveUp()
    await says('The server does not answer at the moment.')
    expect(document.body.textContent).not.toContain('lab')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await panel()
  })

  test('names nobody if none of its instructors is one any more', async () => {
    const { query } = await makeLab()
    site.stores.projects.instructors.clear()
    await start(query)
    expect((await panel()).textContent).not.toMatch(/From|can see it/)
  })

  test('says why one cannot start, who can try again', async () => {
    const { query } = await makeLab()
    await start(query)
    await panel()
    const begin = vi.spyOn(site.stores.labs, 'start').mockRejectedValueOnce(new Error('broke'))
    vi.spyOn(console, 'error').mockReturnValue()
    button('Start').click()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Starting Lab 3 did not work' })
    getByRole(dialog, 'button', { name: 'OK' }).click()
    expect(address.leaveFor).not.toHaveBeenCalled()
    button('Start').click()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledOnce() })
    expect(begin).toHaveBeenCalledTimes(2)
  })

  test('says so if the server cannot tell what it leads to, and shows the list', async () => {
    const { query } = await makeLab()
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string | URL, init?: RequestInit) =>
      `${input}`.endsWith('/labs/link')
        ? Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 }))
        : respond(input, init))
    await start(query)
    await says('Scamper could not open the lab. (It broke)')
    await isListed('Scratch')

    // Nor does it say anything else until there is another answer.
    const said = getByRole(document.body, 'alert')
    const changes = vi.fn()
    new MutationObserver(changes).observe(said, { childList: true, subtree: true })
    const list = vi.spyOn(site.stores.projects, 'list')
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => { expect(list).toHaveBeenCalled() })
    await flushPromises()
    expect(changes).not.toHaveBeenCalled()
  })

  test('cannot be followed by whoever goes on with the projects in this browser', async () => {
    const { query } = await makeLab()
    vi.spyOn(console, 'warn').mockReturnValue()
    site.isAway = (url) => url.endsWith('/projects')
    openPage(query)
    await panel()
    ;(await findByRole(document.body, 'button', { name: /^Show the projects in this/ })).click()
    await says('This is a link to a lab.')
    expect(queryByRole(document.body, 'region')).toBeNull()
  })

  test('cannot be followed by them either if the answer comes after that', async () => {
    const { query } = await makeLab()
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = (url) => url.endsWith('/labs/link')
    openPage(query)
    const instead = await findByRole(document.body, 'button', { name: /^Show the projects in this/ })
    site.isAway = () => false
    const asked = holdBack(site.stores.labs, 'invitation')
    await vi.advanceTimersByTimeAsync(3000)
    await vi.waitFor(() => { expect(asked.calls.begun).toBe(1) })
    instead.click()
    await isListed('Scratch')
    asked.goOn()
    await flushPromises()
    expect(queryByRole(document.body, 'region')).toBeNull()
  })
})

describe('one\'s own project of a lab', () => {
  let lab: string
  let secret: string
  let mine: string

  beforeEach(async () => {
    ({ id: lab, secret } = await makeLab())
    mine = required(await site.stores.labs.start(USER, secret), 'the project').id
  })

  /**
   * Opens the link to a project of the same lab that Ben started, and joins.
   * @param click what presses the button
   */
  async function joinBen(
    click: (join: HTMLElement) => void | Promise<void> = (join) => { join.click() },
  ): Promise<string> {
    const { id } = required(await site.stores.labs.start('Ben', secret), 'the project')
    await site.stores.projects.rename(id, 'Bens')
    await site.stores.shares.addLink(id, 'edit')
    const { links: { edit } } = await site.stores.shares.sharingOf(id)
    await start(new URL(shareLink(edit ?? '')).search)
    await click(await findByRole(document.body, 'button', { name: 'Join' }))
    await says('You have Bens from Ben now.')
    return id
  }

  test('is gone if nothing was in it, once one joins a partner', async () => {
    const bens = await joinBen()
    const said = getByRole(document.body, 'alert')
    expect(said.textContent).toContain('Your own copy of Lab 3 had no changes and was removed.')
    expect(getByRole(said, 'link', { name: 'Open it' }).getAttribute('href')).toBe(ideWith(bens))
    await vi.waitFor(() => { expect(names().sort()).toEqual(['Bens', 'Scratch']) })
    expect(address.leaveFor).not.toHaveBeenCalled()
    // Nor is the link followed again, which would lead away.
    expect(window.location.search).toBe('')
    window.dispatchEvent(new Event('focus'))
    await flushPromises()
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  // The page would be left for the project, along with what it says about one's own.
  test('is said to be gone also after a double click', async () => {
    await joinBen((join) => { join.click(); join.click() })
    await flushPromises()
    await says('Your own copy of Lab 3 had no changes and was removed.')
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  // Coming back to the page asks what the link leads to once more.
  test.each(['before', 'after'])('is said to be gone also if the page asked about the link just %s that', async (when) => {
    const { shares } = site.stores
    const ask = shares.invitation.bind(shares)
    const follow = vi.spyOn(shares, 'follow')
    await joinBen(async (join) => {
      let answerNow: () => void = () => undefined
      vi.spyOn(shares, 'invitation').mockImplementationOnce(async (...asked) => {
        const early = when === 'before' ? await ask(...asked) : undefined
        await new Promise<void>((resolve) => { answerNow = resolve })
        return early ?? ask(...asked)
      })
      window.dispatchEvent(new Event('focus'))
      join.click()
      await vi.waitFor(() => { expect(follow).toHaveBeenCalled() })
      await flushPromises()
      answerNow()
    })
    await flushPromises()
    await says('Your own copy of Lab 3 had no changes and was removed.')
    expect(queryByRole(document.body, 'button', { name: 'Join' })).toBeNull()
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test('stays if something was, and can be taken out once the link has ended', async () => {
    await write(new ServerProjects(BASE_URL), mine, { 'a.scm': 'mine' })
    await joinBen()
    const said = () => getByRole(document.body, 'alert')
    expect(said().textContent).toContain(
      'You also have your own Lab 3. It was changed or shared, so it stays in your list, and in the lab.')
    expect(getByRole(said(), 'link', { name: 'Open yours' }).getAttribute('href')).toBe(ideWith(mine))
    expect(said().textContent).toContain('once the lab\'s link has ended.')
    expect(queryByRole(said(), 'button')).toBeNull()

    await site.stores.labs.endLink(lab)
    window.dispatchEvent(new Event('focus'))
    ;(await findByRole(said(), 'button', { name: 'Take it out of the lab' })).click()
    await answer('Take Lab 3 out of the lab?', 'Take It Out')
    await vi.waitFor(() => { expect(status()).toBe('Lab 3 is not in the lab any more.') })
    expect(await site.stores.projects.roleOf('hart', mine)).toBeUndefined()
    expect(said().textContent).toContain('so it stays in your list.')
    expect(queryByRole(said(), 'button')).toBeNull()
  })

  test('is taken out by its menu, not before the lab\'s link has ended', async () => {
    await site.stores.shares.addLink(mine, 'edit')
    const { links: { edit } } = await site.stores.shares.sharingOf(mine)
    await site.stores.shares.follow('Ben', edit ?? '')
    await start()
    const label = 'Take It Out of the Lab (once the lab\'s link has ended)'
    expect(await menuOf('Lab 3')).toEqual(
      ['Share…', 'Rename…', 'Make a Copy…', label, 'Archive'])
    expect(getByRole(document.body, 'menuitem', { name: label }).getAttribute('aria-disabled'))
      .toBe('true')

    await site.stores.labs.endLink(lab)
    unmount?.()
    await start()
    await pick('Lab 3', 'Take It Out of the Lab…')
    await answer('Take Lab 3 out of the lab?', 'Cancel')
    await flushPromises()
    expect(await site.stores.projects.roleOf('hart', mine)).toBe('instructor')
    await pick('Lab 3', 'Take It Out of the Lab…')
    expect(await answer('Take Lab 3 out of the lab?', 'Take It Out')).toContain(
      'The instructors of Lab 3 do not see it any more. The project stays as it is, for Ben too.')
    await vi.waitFor(() => { expect(status()).toBe('Lab 3 is not in the lab any more.') })
    expect(await site.stores.projects.roleOf('hart', mine)).toBeUndefined()
    expect(await site.stores.projects.roleOf('Ben', mine)).toBe('edit')
    expect(await menuOf('Lab 3')).not.toContain('Take It Out of the Lab…')
  })

  test('is not taken out if there is a new link by then', async () => {
    await site.stores.labs.endLink(lab)
    await start()
    await site.stores.labs.renewLink(lab)
    await pick('Lab 3', 'Take It Out of the Lab…')
    await answer('Take Lab 3 out of the lab?', 'Take It Out')
    expect(await answer('Taking Lab 3 out of the lab did not work', 'OK'))
      .toContain('The lab\'s link still works')
    expect(status()).toBe('')
    expect(await site.stores.projects.roleOf('hart', mine)).toBe('instructor')
  })

  test('is taken out also while it is archived', async () => {
    await site.stores.labs.endLink(lab)
    await start()
    await pick('Lab 3', 'Archive')
    ;(await findByRole(document.body, 'button', { name: 'Show archived (1)' })).click()
    await findByRole(document.body, 'table', { name: 'Archived projects' })
    expect(await menuOf('Lab 3')).toEqual(
      ['Unarchive', 'Make a Copy…', 'Share…', 'Take It Out of the Lab…', 'Delete…'])
  })

  test('is not taken out by a partner', async () => {
    await site.stores.projects.create({ id: 'plain', ownerId: USER, name: 'Plain' })
    await site.stores.labs.endLink(lab)
    await joinBenLater()
    await start()
    expect(await menuOf('Bens')).toEqual(['Make a Copy…', 'Archive', 'Leave…'])
    expect(await menuOf('Plain')).not.toContain('Take It Out of the Lab…')
  })

  /** Has Ben share his with whoever is here. */
  async function joinBenLater() {
    await site.stores.projects.create(
      { id: 'bens', ownerId: 'Ben', name: 'Bens', labId: lab })
    await site.stores.shares.addLink('bens', 'edit')
    const { links: { edit } } = await site.stores.shares.sharingOf('bens')
    await site.stores.shares.follow(USER, edit ?? '')
  }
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

  const panel = () => findByRole(document.body, 'region', { name: 'Lab 3' })
  const roleHere = () => site.stores.projects.roleOf(USER, 'bens')
  /** Waits until this page is left for the project, so that the back button does not lead here. */
  const isOpened = async () => {
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    await flushPromises()
    expect(address.leaveFor.mock.calls).toEqual([[ideWith('bens'), 'replace']])
  }

  // Or any website could have its visitors join a project (#1007).
  test('says whose project it is, and has one join it only by the button', async () => {
    await start(link)
    expect((await panel()).textContent).toContain('Ben shares this project with you. You can edit its files.')
    await isListed('Scratch')
    window.dispatchEvent(new Event('focus'))
    await flushPromises()
    expect(await roleHere()).toBeUndefined()
    expect(address.leaveFor).not.toHaveBeenCalled()
    expect(queryByRole(document.body, 'alert')).toBeNull()

    button('Join').click()
    await isOpened()
    expect(await roleHere()).toBe('edit')
  })

  test('opens the project at once for whoever has it', async () => {
    const { shares } = site.stores
    await shares.follow(USER, new URLSearchParams(link).get('join') ?? '')
    openPage(link)
    await isOpened()
    expect(queryByRole(document.body, 'button', { name: 'Join' })).toBeNull()
  })

  // An older server does not know that address. It must not join anyone for that.
  test('has nobody join if the server does not say whose project it is', async () => {
    vi.spyOn(site.stores.shares, 'invitation').mockResolvedValue(undefined)
    await start(link)
    await says('does not lead to a project any more')
    expect(await roleHere()).toBeUndefined()
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test('cannot be followed by whoever goes on with the projects in this browser', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    site.isAway = (url) => url.endsWith('/projects')
    openPage(link)
    await panel()
    ;(await findByRole(document.body, 'button', { name: /^Show the projects in this/ })).click()
    await says('Someone shares a project with you.')
    expect(queryByRole(document.body, 'region')).toBeNull()
  })

  test('says so if it has ended by the time that one joins', async () => {
    await start(link)
    await panel()
    await site.stores.shares.removeLink('bens', 'edit')
    button('Join').click()
    await says('does not lead to a project any more')
    expect(queryByRole(document.body, 'region', { name: 'Lab 3' })).toBeNull()
    expect(window.location.search).toBe('')
    expect(await roleHere()).toBeUndefined()
  })

  test('says why joining did not work, and lets one try again', async () => {
    await start(link)
    await panel()
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string | URL, init?: RequestInit) => `${input}`.endsWith('/join')
      ? Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 }))
      : respond(input, init))
    button('Join').click()
    expect(await answer('Joining Lab 3 did not work', 'OK')).toContain('It broke')
    vi.stubGlobal('fetch', respond)
    button('Join').click()
    await isOpened()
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
    getByRole(dialog, 'button', { name: 'Not now' }).click()
    window.dispatchEvent(new Event('focus'))
    await flushPromises()
    expect(queryByRole(document.body, 'dialog')).toBeNull()
    expect(banner()).toContain('Someone shares a project with you.')
    getByRole(getByRole(document.body, 'alert'), 'button', { name: 'Sign in' }).click()
    await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
  })

  test('is asked about once the server is back', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = (url) => url.endsWith('/projects/link')
    openPage(link)
    await says('The server does not answer at the moment.')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await panel()
  })

  test('is asked about once the server is back, also if it did not answer', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = (url) => url.endsWith('/projects/link')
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
    await panel()
  })

  test('says why it cannot be followed, and is once the page is looked at again', async () => {
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string | URL, init?: RequestInit) => `${input}`.endsWith('/projects/link')
      ? Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 }))
      : respond(input, init))
    await start(link)
    expect(banner()).toContain('could not open the project that is shared with you. (It broke)')
    await isListed('Scratch')
    vi.stubGlobal('fetch', respond)
    window.dispatchEvent(new Event('focus'))
    await panel()
    expect(queryByRole(document.body, 'alert')).toBeNull()
  })

  test('does not ask whoever has chosen the projects in this browser to sign in', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = (url) => url.endsWith('/projects/link')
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

  test('a new project is made once the server is back', async () => {
    openPage()
    await says('The server does not answer at the moment.')
    button('New Project…').click()
    await answer('New project', 'Create', 'Lab 3')
    await vi.advanceTimersByTimeAsync(10_000)
    expect(status()).toBe('Creating Lab 3…')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    const id = await idOf(new ServerProjects(BASE_URL), 'Lab 3')
    expect(address.leaveFor.mock.calls).toEqual([[ideWith(id)]])
  })

  test('or in this browser, for whoever goes on there', async () => {
    openPage()
    await says('The server does not answer at the moment.')
    button('New Project…').click()
    await answer('New project', 'Create', 'Lab 3')
    await says('Creating Lab 3…')
    button('Show the projects in this browser instead').click()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    const id = await idOf(new BrowserProjects(), 'Lab 3')
    expect(address.leaveFor.mock.calls).toEqual([[ideWith(id)]])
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
    ;(await findByRole(document.body, 'button', { name: 'Not now' })).click()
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

  test('the page is not left for a new project while that is copied', async () => {
    const here = new BrowserProjects()
    await write(here, await here.create('Lab 3'), { 'main.scm': '1' })
    openPage()
    button('New Project…').click()
    await answer('New project', 'Create', 'Lab 4')
    await answer('Copy your files into your account?', 'Copy')
    const { calls, goOn } = holdBack(ServerProjects.prototype, 'create')
    await vi.waitFor(() => { expect(calls.begun).toBe(1) })
    await new Promise((resolve) => { setTimeout(resolve, 50) })
    expect(address.leaveFor).not.toHaveBeenCalled()
    goOn()
    await answer('Copied your files', 'OK')
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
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

  const changePassword = async () => {
    button('Change password…').click()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Change your password' })
    for (const label of [/^Current password/, /^New password \(/, /^New password again/]) {
      fireEvent.input(getByLabelText(dialog, label), { target: { value: `${PASSWORD}, longer` } })
    }
    getByRole(dialog, 'button', { name: 'Change Password' }).click()
  }

  test('someone changes their password, and stays signed in (#920)', async () => {
    await start()
    await changePassword()
    await answer('Your password is changed', 'OK')
    await flushPromises()
    expect(document.querySelector('dialog[open]')).toBeNull()
    expect([address.restart.mock.calls, address.leaveFor.mock.calls]).toEqual([[], []])
    expect(localStorage.getItem('scamper-account-changed')).toBeNull()
  })

  test('someone whose session has ended signs in before changing their password', async () => {
    await start()
    site.hasForgotten = true
    await changePassword()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    expect(dialog.textContent).toContain('Your session ended.')
    expect(document.querySelectorAll('dialog[open]')).toHaveLength(1)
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
    getByRole(dialog, 'button', { name: 'Not now' }).click()
    await vi.waitFor(() => { expect(address.restart.mock.calls).toEqual([[true]]) })
  })
})
