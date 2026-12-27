import {
  findByRole,
  fireEvent,
  getAllByRole,
  getByRole,
  queryByRole,
} from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { setLabView } from '../../../src/app/labs/lab-view'
import LabsApp from '../../../src/app/labs/LabsApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { labsPageWith } from '../../../src/app/web/page-project'
import { labLink } from '../../../src/app/web/share-link'
import { setAccount } from '../../../src/fs/account'
import { required } from '../../dom'
import { USER } from '../../stubs/file-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { Site } from '../../stubs/site'
import { answer, button, menuOf, pick, says, status } from '../page'

// The page on which instructors run labs (#904), with the server's own routes at the other
// end. Whoever is signed in is Ada, and an instructor here.

const address = vi.hoisted(() => ({ leaveFor: vi.fn(), restart: vi.fn() }))
vi.mock('../../../src/app/web/page-project', async (original) => ({
  ...await original<object>(),
  leaveFor: address.leaveFor,
}))
vi.mock('../../../src/app/web/server-session', async (original) => ({
  ...await original<object>(),
  restart: address.restart,
}))

const HART = 'hart'

let site: Site
let unmount: (() => void) | undefined

beforeEach(() => {
  installMemoryStorage()
  site = Site.install()
  for (const who of [USER, HART]) site.stores.projects.instructors.add(who)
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
  uninstallMemoryStorage()
})

/** Opens the list of labs, or the page of the lab `id`. */
function openPage(id?: string) {
  window.history.replaceState(null, '', `/${id === undefined ? 'labs.html' : labsPageWith(id)}`)
  const page = mount(LabsApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
}

/** Opens the page, and waits until it has the labs. */
async function start(id?: string) {
  openPage(id)
  await vi.waitFor(() => { expect(document.body.textContent).not.toContain('Loading…') })
}

async function makeLab(name = 'Lab 3', starter: string | null = null, owner = USER) {
  const lab = required(await site.stores.labs.create(owner, name, starter), 'the lab')
  return { id: lab.id, link: lab.link ?? '' }
}

const begin = async (link: string, student: string) =>
  required(await site.stores.labs.start(student, link), 'the project').id

const makeProject = async (name: string) =>
  site.stores.projects.create({ id: name, ownerId: USER, name })

/** @returns the text of the cells of each row, without its menu */
const rows = () => getAllByRole(document.body, 'row').slice(1).map((row) =>
  getAllByRole(row, 'cell').map((cell) => cell.textContent.trim()).filter((text) => text !== ''))
const isShown = (...expected: string[][]) =>
  vi.waitFor(() => { expect(rows()).toEqual(expected) })
const labs = () => site.stores.labs.list(USER)

/** Chooses `choice` in the dialog that asks what students start with. @returns the choices */
async function choose(choice: string, confirm = 'Make Lab') {
  const dialog = await findByRole(document.body, 'dialog', { name: 'What students start with' })
  const select = getByRole<HTMLSelectElement>(dialog, 'combobox')
  const all = [...select.options].map((option) => option.text)
  const wanted = required([...select.options].find(({ text }) => text.startsWith(choice)), choice)
  fireEvent.change(select, { target: { value: wanted.value } })
  getByRole(dialog, 'button', { name: confirm }).click()
  return { said: dialog.textContent, all }
}

/** Has the browser copy things with `writeText`. */
function copyWith(writeText: () => Promise<void>) {
  vi.stubGlobal('navigator', Object.assign(navigator, { clipboard: { writeText } }))
}

// First, since what a page has found out about a server stays for all of this file.
test('without a server, there are no labs', async () => {
  site.hasServer = false
  openPage()
  await says('Labs take a server with accounts, and this copy of Scamper has none.')
  expect(queryByRole(document.body, 'button', { name: 'New Lab…' })).toBeNull()
})

describe('the list of labs', () => {
  test('says how to begin', async () => {
    await start()
    await says('No labs yet. New Lab… makes one, and gives you a link for your students.')
  })

  test('has those that one runs, the newest first', async () => {
    vi.useFakeTimers({ toFake: ['Date'], now: new Date('2026-09-01T10:00:00Z') })
    await makeProject('lab3-starter')
    const old = await makeLab('Lab 2')
    await site.stores.labs.endLink(old.id)
    vi.setSystemTime(new Date('2026-09-02T10:00:00Z'))
    const lab = await makeLab('Lab 3', 'lab3-starter')
    vi.setSystemTime(new Date('2026-09-03T10:00:00Z'))
    const other = await makeLab('Lab of Hart', null, HART)
    await site.stores.labs.addStaff(other.id, USER)
    await makeLab('Not this one', null, HART)
    const project = await begin(lab.link, 'ben')
    await begin(lab.link, 'cleo')
    await site.stores.documents.write(
      { projectId: project, name: 'a.scm' }, new Uint8Array(), undefined, 'ben')
    vi.setSystemTime(new Date('2026-09-03T10:02:00Z'))

    await start()
    expect(rows()).toEqual([
      ['Lab of Hart from hart', 'none', '0', 'Copy link', 'none yet'],
      ['Lab 3', 'lab3-starter', '2', 'Copy link', '2 minutes ago'],
      ['Lab 2', 'none', '0', 'ended', 'none yet'],
    ])
    expect(getByRole(document.body, 'link', { name: 'Lab 3' }).getAttribute('href'))
      .toBe(`labs.html?lab=${lab.id}`)
    expect(getByRole(document.body, 'link', { name: 'Projects' }).getAttribute('href'))
      .toBe('projects.html')
  })

  test('is not for others, who are told so', async () => {
    site.stores.projects.instructors.delete(USER)
    await start()
    await says('Only instructors run labs. The administrator of this server decides who is one.')
    expect(queryByRole(document.body, 'button', { name: 'New Lab…' })).toBeNull()
  })

  test('is asked for again when someone comes back to the page', async () => {
    await start()
    await makeLab()
    window.dispatchEvent(new Event('focus'))
    await isShown(['Lab 3', 'none', '0', 'Copy link', 'none yet'])
  })

  test('has someone sign in first', async () => {
    site.user = null
    openPage()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    expect(dialog.textContent).toContain('Sign in to see your labs.')
    getByRole(dialog, 'button', { name: 'Not now' }).click()
    await says('Sign in to see your labs.')
    // Once is enough.
    window.dispatchEvent(new Event('focus'))
    await flushPromises()
    expect(dialog.hasAttribute('open')).toBe(false)
  })

  test('waits for a server that does not answer', async () => {
    await makeLab()
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
    site.isAway = () => true
    openPage()
    await says('The server does not answer at the moment. Scamper keeps trying.')
    expect(document.body.textContent).not.toContain('Not up to date.')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await isShown(['Lab 3', 'none', '0', 'Copy link', 'none yet'])
    expect(queryByRole(document.body, 'alert')).toBeNull()
  })

  test('says why the server cannot show it', async () => {
    vi.spyOn(site.stores.labs, 'list').mockRejectedValue(new Error('broke'))
    vi.spyOn(console, 'error').mockReturnValue()
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string | URL, init?: RequestInit) =>
      `${input}`.endsWith('/labs')
        ? Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 }))
        : respond(input, init))
    openPage()
    await says('Scamper cannot show your labs. (It broke)')
  })
})

test('the list is not asked for again and again', async () => {
  vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
  await start()
  const list = vi.spyOn(site.stores.labs, 'list')
  await vi.advanceTimersByTimeAsync(10_000)
  expect(list).not.toHaveBeenCalled()
})

describe('a new lab', () => {
  test('starts with one\'s own project, and its link is one for students', async () => {
    await makeProject('starter')
    await site.stores.projects.create({ id: 'other', ownerId: HART, name: 'Not mine' })
    await site.stores.shares.addLink('other', 'edit')
    const { links } = await site.stores.shares.sharingOf('other')
    await site.stores.shares.follow(USER, links.edit ?? '')
    await start()
    button('New Lab…').click()
    await answer('New lab', 'Next', '  Lab 3 ')
    const { all } = await choose('starter')
    expect(all).toEqual(['No files', 'starter (changed just now)'])
    await vi.waitFor(() => {
      expect(status()).toBe('Lab 3 is ready. Copy its link, and send it to your students.')
    })
    await isShown(['Lab 3', 'starter', '0', 'Copy link', 'none yet'])

    const writeText = vi.fn(() => Promise.resolve())
    copyWith(writeText)
    button('Copy link of Lab 3').click()
    await vi.waitFor(() => { expect(status()).toBe('The link of Lab 3 is copied.') })
    const [{ link }] = await labs()
    expect(writeText.mock.calls).toEqual([[labLink(link ?? '')]])
    expect(new URL(labLink(link ?? '')).pathname).toMatch(/projects\.html$/)

    // Or it would not be read out the second time.
    writeText.mockReturnValue(new Promise(() => undefined))
    button('Copy link of Lab 3').click()
    await vi.waitFor(() => { expect(status()).toBe('') })
  })

  test('can start with no files', async () => {
    await makeProject('starter')
    await start()
    button('New Lab…').click()
    await answer('New lab', 'Next', 'Lab 3')
    await choose('No files')
    await isShown(['Lab 3', 'none', '0', 'Copy link', 'none yet'])
  })

  test('is not made without a name, or if one gives up', async () => {
    await start()
    button('New Lab…').click()
    await answer('New lab', 'Next', ' ')
    expect(await answer(undefined, 'OK')).toContain('A lab needs a name.')
    button('New Lab…').click()
    await answer('New lab', 'Next', 'Lab 3')
    await choose('No files', 'Cancel')
    await flushPromises()
    expect(await labs()).toEqual([])
  })

  test('says why it was not made', async () => {
    await start()
    site.stores.projects.instructors.delete(USER)
    button('New Lab…').click()
    await answer('New lab', 'Next', 'Lab 3')
    await choose('No files')
    expect(await answer('Making Lab 3 did not work', 'OK'))
      .toContain('Only an instructor can make a lab')
  })

  test('says why the projects to start from cannot be listed', async () => {
    await start()
    site.isAway = (url) => url.endsWith('/projects')
    button('New Lab…').click()
    await answer('New lab', 'Next', 'Lab 3')
    await answer('Listing your projects did not work', 'OK')
    expect(await labs()).toEqual([])
  })
})

describe('the link of a lab', () => {
  test('is shown if the browser does not let it be copied', async () => {
    const { link } = await makeLab()
    copyWith(() => Promise.reject(new Error('no')))
    await start()
    button('Copy link of Lab 3').click()
    expect(await answer('The link of Lab 3', 'OK')).toContain(labLink(link))
    expect(status()).toBe('')
  })

  test('ends, and another one can be made', async () => {
    const { link } = await makeLab()
    await start()
    await pick('Lab 3', 'End Link…')
    await answer('End the link of Lab 3?', 'Cancel')
    await flushPromises()
    expect((await labs())[0].link).toBe(link)
    await pick('Lab 3', 'End Link…')
    expect(await answer('End the link of Lab 3?', 'End Link'))
      .toContain('can take their projects out of the lab')
    await isShown(['Lab 3', 'none', '0', 'ended', 'none yet'])
    expect(status()).toBe('The link of Lab 3 has ended.')
    expect((await labs())[0].link).toBeNull()

    await pick('Lab 3', 'New Link')
    await isShown(['Lab 3', 'none', '0', 'Copy link', 'none yet'])
    expect(status()).toBe('Lab 3 has a new link. Copy it, and send it to your students.')
    expect((await labs())[0].link).not.toBe(link)
  })
})

describe('a lab', () => {
  test('gets another name, but not the projects in it', async () => {
    const { link } = await makeLab()
    const project = await begin(link, 'ben')
    await start()
    await pick('Lab 3', 'Rename…')
    await answer('Rename lab', 'Rename', 'Lab 4')
    await vi.waitFor(() => { expect(status()).toBe('Lab 3 is now called Lab 4.') })
    expect((await labs()).map(({ name }) => name)).toEqual(['Lab 4'])
    expect((await site.stores.projects.find('ben', project))?.name).toBe('Lab 3')
    const rename = vi.spyOn(site.stores.labs, 'rename')
    await pick('Lab 4', 'Rename…')
    await answer('Rename lab', 'Rename', ' Lab 4 ')
    await flushPromises()
    expect(rename).not.toHaveBeenCalled()
  })

  test('gets another starter, which begins with the one that it has', async () => {
    for (const name of ['first', 'second']) await makeProject(name)
    await makeLab('Lab 3', 'first')
    await start()
    await pick('Lab 3', 'Change Starter…')
    const { all, said } = await choose('second', 'Change Starter')
    expect(all[0]).toMatch(/^first /)
    expect(all.length).toBe(3)
    expect(said).toContain('Those who have started Lab 3 already keep what they have.')
    await isShown(['Lab 3', 'second', '0', 'Copy link', 'none yet'])
    expect(status()).toBe('Changed what students start Lab 3 with.')
    await pick('Lab 3', 'Change Starter…')
    await choose('No files', 'Change Starter')
    await isShown(['Lab 3', 'none', '0', 'Copy link', 'none yet'])
  })

  test('says that its starter is gone, and gets another', async () => {
    await makeProject('starter')
    await makeProject('other')
    await makeLab('Lab 3', 'starter')
    await site.stores.projects.remove('starter')
    await start()
    expect(rows()[0][1]).toContain('The starter is gone, so new students start empty.')
    button('Change Starter of Lab 3').click()
    await choose('other', 'Change Starter')
    await isShown(['Lab 3', 'other', '0', 'Copy link', 'none yet'])
  })

  test('says so only where someone can still start, and whose it is can change that', async () => {
    await site.stores.projects.create({ id: 'starter', ownerId: HART, name: 'starter' })
    const { id } = await makeLab('Lab 3', 'starter', HART)
    await site.stores.labs.addStaff(id, USER)
    await site.stores.projects.remove('starter')
    await start()
    expect(rows()[0][1]).toBe('The starter is gone, so new students start empty.')
    await site.stores.labs.endLink(id)
    window.dispatchEvent(new Event('focus'))
    await isShown(['Lab 3 from hart', 'gone', '0', 'ended', 'none yet'])
  })

  test('is deleted once its name is typed, and its projects stay', async () => {
    const { link } = await makeLab()
    const project = await begin(link, 'ben')
    await start()
    await pick('Lab 3', 'Delete…')
    expect(await answer('Delete Lab 3 for good?', 'Delete for Good', 'Lab 2'))
      .toContain('Students keep the projects that they have started')
    await answer(undefined, 'OK')
    expect((await labs()).length).toBe(1)
    await pick('Lab 3', 'Delete…')
    await answer('Delete Lab 3 for good?', 'Delete for Good', 'Lab 3')
    await vi.waitFor(() => { expect(status()).toBe('Deleted Lab 3.') })
    await says('No labs yet.')
    expect(await site.stores.projects.roleOf('ben', project)).toBe('owner')
    expect(address.leaveFor).not.toHaveBeenCalled()
    // Its row had the focus.
    await vi.waitFor(() => { expect(document.activeElement).toBe(button('New Lab…')) })
  })

  test('of someone else is only left', async () => {
    const { id } = await makeLab('Lab 3', null, HART)
    await site.stores.labs.addStaff(id, USER)
    await start()
    expect(await menuOf('Lab 3')).toEqual(['Leave…'])
    getByRole(document.body, 'menuitem', { name: 'Leave…' }).click()
    expect(await answer('Leave Lab 3?', 'Leave')).toContain('To run it with hart again')
    await vi.waitFor(() => { expect(status()).toBe('You have left Lab 3.') })
    expect(await labs()).toEqual([])
    expect((await site.stores.labs.list(HART)).length).toBe(1)
  })
})

describe('the instructors of a lab', () => {
  const dialog = () => findByRole(document.body, 'dialog', { name: 'Instructors of Lab 3' })
  const staffOf = async (id: string) => {
    const lab = required(await site.stores.labs.find(USER, id), 'the lab')
    return (await site.stores.labs.describe(lab)).staff.map(({ name }) => name)
  }

  test('are added by address, and removed', async () => {
    const { id } = await makeLab()
    await start()
    expect(await menuOf('Lab 3')).toEqual(
      ['Rename…', 'Change Starter…', 'End Link…', 'Instructors…', 'Delete…'])
    getByRole(document.body, 'menuitem', { name: 'Instructors…' }).click()
    const shown = await dialog()
    await vi.waitFor(() => { expect(shown.textContent).toContain('Nobody but you yet.') })
    const field = getByRole<HTMLInputElement>(shown, 'textbox', { name: /Email/ })

    fireEvent.input(field, { target: { value: 'nobody' } })
    fireEvent.submit(required(field.form, 'the form'))
    await vi.waitFor(() => {
      expect(getByRole(shown, 'status').textContent).toBe('No other instructor has that address')
    })
    expect(field.value).toBe('nobody')

    fireEvent.input(field, { target: { value: HART } })
    fireEvent.submit(required(field.form, 'the form'))
    await vi.waitFor(() => {
      expect(getByRole(shown, 'status').textContent).toBe('hart runs the lab with you now.')
    })
    expect([await staffOf(id), field.value]).toEqual([['hart'], ''])

    const removal = getByRole(shown, 'button', { name: 'Remove hart' })
    removal.focus()
    removal.click()
    await vi.waitFor(() => {
      expect(getByRole(shown, 'status').textContent).toBe('hart does not run the lab any more.')
    })
    expect(await staffOf(id)).toEqual([])
    await vi.waitFor(() => { expect(document.activeElement).toBe(field) })
    getByRole(shown, 'button', { name: 'Done' }).click()
    await vi.waitFor(() => { expect(shown.isConnected).toBe(false) })
  })

  /** Opens the dialog for a lab, and has the server answer `answers` when Hart is added. */
  async function add(answers: () => Promise<Response>) {
    await makeLab()
    await start()
    await pick('Lab 3', 'Instructors…')
    const shown = await dialog()
    const adding = getByRole<HTMLButtonElement>(shown, 'button', { name: 'Add' })
    expect(adding.disabled).toBe(true)
    await vi.waitFor(() => { expect(adding.disabled).toBe(false) })
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', async (input: string | URL, init?: RequestInit) => {
      const answer = await respond(input, init)
      return init?.method === 'PUT' ? answers() : answer
    })
    const field = getByRole<HTMLInputElement>(shown, 'textbox', { name: /Email/ })
    fireEvent.input(field, { target: { value: HART } })
    fireEvent.submit(required(field.form, 'the form'))
    return { shown, adding }
  }

  test('are asked for again if an answer is lost, as it can have been done', async () => {
    let lose: () => void = () => undefined
    const { shown, adding } = await add(() => new Promise((_, reject) => {
      lose = () => { reject(new TypeError('Failed to fetch')) }
    }))
    await vi.waitFor(() => { expect(adding.disabled).toBe(true) })
    await flushPromises()
    vi.spyOn(console, 'warn').mockReturnValue()
    lose()
    await findByRole(shown, 'button', { name: 'Remove hart' })
    expect(getByRole(shown, 'status').textContent).toContain('cannot reach the server')
    await vi.waitFor(() => { expect(adding.disabled).toBe(false) })
  })

  test('are not shown any more once the session has ended', async () => {
    const { shown } = await add(() => {
      site.hasForgotten = true
      return Promise.resolve(Response.json({ error: 'Not signed in' }, { status: 401 }))
    })
    const signIn = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    expect(signIn.textContent).toContain('Your session ended.')
    await vi.waitFor(() => { expect(shown.isConnected).toBe(false) })
  })

  test('cannot be told of a lab that is gone', async () => {
    const { id } = await makeLab()
    await start()
    await menuOf('Lab 3')
    await site.stores.labs.remove(id)
    getByRole(document.body, 'menuitem', { name: 'Instructors…' }).click()
    expect(await answer('Showing the instructors did not work', 'OK'))
      .toContain('This lab is not here any more.')
    expect(queryByRole(document.body, 'dialog', { name: 'Instructors of Lab 3' })).toBeNull()
  })
})

describe('the page of a lab', () => {
  beforeEach(() => {
    // The tiles have tests of their own, with a server that they can connect to.
    setLabView('list')
    vi.stubGlobal('WebSocket', class { close() { /* It never was open. */ } })
  })

  const title = () => getByRole(document.body, 'heading', { level: 1 }).textContent

  /** Has the page ask again now, as it does every few seconds. */
  const tick = () => vi.advanceTimersByTimeAsync(3000)
  const useTimers = () => {
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval', 'setTimeout', 'clearTimeout'] })
  }

  test('says how to begin', async () => {
    await makeProject('starter')
    const { id, link } = await makeLab('Lab 3', 'starter')
    await start(id)
    expect(title()).toBe('Lab 3')
    await says('0 groups. New students start with a copy of starter.')
    await says('Nobody has started yet. Copy the link, and send it to your students.')
    const writeText = vi.fn(() => Promise.resolve())
    copyWith(writeText)
    button('Copy Link').click()
    await vi.waitFor(() => { expect(writeText).toHaveBeenCalledWith(labLink(link)) })
    // The way back.
    expect(getByRole(document.body, 'link', { name: 'Labs' }).getAttribute('href')).toBe('labs.html')
  })

  test('has what each group did last, and goes on asking', async () => {
    vi.useFakeTimers({
      toFake: ['setInterval', 'clearInterval', 'setTimeout', 'clearTimeout', 'Date'],
    })
    const { id, link } = await makeLab()
    const project = await begin(link, 'ben')
    await start(id)
    await isShown(['ben', 'just now', 'none yet'])
    await says('1 group. New students start with no files.')

    await site.stores.shares.addLink(project, 'edit')
    const { links: { edit } } = await site.stores.shares.sharingOf(project)
    await site.stores.shares.follow('cleo', edit ?? '')
    await begin(link, 'dan')
    await site.stores.documents.write(
      { projectId: project, name: 'lab.scm' }, new Uint8Array(), undefined, 'cleo')
    await tick()
    await isShown(['ben and cleo', 'lab.scm', 'just now', 'just now'], ['dan', 'just now', 'none yet'])
    vi.setSystemTime(Date.now() + 2 * 60_000)
    await tick()
    await isShown(
      ['ben and cleo', 'lab.scm', '2 minutes ago', '2 minutes ago'],
      ['dan', '2 minutes ago', 'none yet'])
  })

  test('does not ask while one is typing in a dialog, which signing in would take over', async () => {
    useTimers()
    const { id } = await makeLab()
    await start(id)
    await pick('Lab 3', 'Rename…')
    const describeLab = vi.spyOn(site.stores.labs, 'describe')
    await tick()
    expect(describeLab).not.toHaveBeenCalled()
    await answer('Rename lab', 'Cancel')
    await tick()
    expect(describeLab).toHaveBeenCalledOnce()
  })

  test('does not ask while nobody looks, or while someone signs in', async () => {
    useTimers()
    const { id } = await makeLab()
    await start(id)
    const describeLab = vi.spyOn(site.stores.labs, 'describe')
    const hidden = vi.spyOn(document, 'hidden', 'get').mockReturnValue(true)
    await tick()
    expect(describeLab).not.toHaveBeenCalled()
    hidden.mockReturnValue(false)
    document.dispatchEvent(new Event('visibilitychange'))
    await vi.waitFor(() => { expect(describeLab).toHaveBeenCalledOnce() })

    site.hasForgotten = true
    await tick()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
    expect(dialog.textContent).toContain('Your session ended.')
    site.hasForgotten = false
    describeLab.mockClear()
    await tick()
    expect(describeLab).not.toHaveBeenCalled()
  })

  test('stays as it was while the server does not answer', async () => {
    useTimers()
    const { id, link } = await makeLab()
    await begin(link, 'ben')
    await start(id)
    site.isAway = () => true
    await tick()
    await says('Not up to date. The server does not answer at the moment. Scamper keeps trying.')
    expect(rows()).toEqual([['ben', 'just now', 'none yet']])
    site.isAway = () => false
    await tick()
    await vi.waitFor(() => { expect(queryByRole(document.body, 'alert')).toBeNull() })
  })

  test('says what it means that the link has ended', async () => {
    const { id, link } = await makeLab()
    await begin(link, 'ben')
    await start(id)
    await pick('Lab 3', 'End Link…')
    await answer('End the link of Lab 3?', 'End Link')
    await says('The link has ended, so nobody else can start. Students can take their projects out')
    expect(queryByRole(document.body, 'button', { name: 'Copy Link' })).toBeNull()
  })

  test('says nothing of how students start once the link has ended', async () => {
    await makeProject('starter')
    const { id } = await makeLab('Lab 3', 'starter')
    await site.stores.projects.remove('starter')
    await site.stores.labs.endLink(id)
    await start(id)
    await says('0 groups. The link has ended')
    expect(document.body.textContent).not.toMatch(/The starter is gone|Nobody has started yet/)
  })

  test('says that the starter is gone, and gets another', async () => {
    for (const name of ['starter', 'other']) await makeProject(name)
    const { id } = await makeLab('Lab 3', 'starter')
    await site.stores.projects.remove('starter')
    await start(id)
    await says('The starter is gone, so new students start empty.')
    button('Change Starter').focus()
    button('Change Starter').click()
    await choose('other', 'Change Starter')
    await says('New students start with a copy of other.')
    expect(document.body.textContent).not.toContain('The starter is gone')
    // The button that had the focus went with it.
    await vi.waitFor(() => { expect(document.activeElement).toBe(button('Actions for Lab 3')) })
  })

  test('says whose it is, who alone changes it', async () => {
    await site.stores.projects.create({ id: 'starter', ownerId: HART, name: 'starter' })
    const { id } = await makeLab('Lab 3', 'starter', HART)
    await site.stores.labs.addStaff(id, USER)
    await site.stores.projects.remove('starter')
    await start(id)
    await says('0 groups. From hart.')
    await says('The starter is gone, so new students start empty.')
    expect(queryByRole(document.body, 'button', { name: 'Change Starter' })).toBeNull()
    expect(await menuOf('Lab 3')).toEqual(['Leave…'])
    getByRole(document.body, 'menuitem', { name: 'Leave…' }).click()
    await answer('Leave Lab 3?', 'Leave')
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledWith('labs.html', 'replace') })
  })

  test('is left once the lab is deleted there, which is no news then', async () => {
    useTimers()
    const { id } = await makeLab()
    await start(id)
    expect(document.title).toBe('Lab 3 · Scamper')
    await pick('Lab 3', 'Delete…')
    await answer('Delete Lab 3 for good?', 'Delete for Good', 'Lab 3')
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledWith('labs.html', 'replace') })
    await tick()
    await vi.waitFor(() => { expect(status()).toBe('Deleted Lab 3.') })
    expect(queryByRole(document.body, 'alert')).toBeNull()
  })

  test('says so if it is not there, or not any more', async () => {
    useTimers()
    const { id } = await makeLab()
    await start(id)
    await menuOf('Lab 3')
    await site.stores.labs.remove(id)
    await tick()
    await says('This lab is not here any more. It was deleted, or you do not run it.')
    expect(queryByRole(document.body, 'menu')).toBeNull()
    expect(getByRole(document.body, 'link', { name: 'See your labs' }).getAttribute('href'))
      .toBe('labs.html')
    expect(queryByRole(document.body, 'button', { name: /Lab 3|Copy/ })).toBeNull()
  })

  test('says so for any address that is not a lab\'s', async () => {
    await start('../projects')
    await says('This lab is not here any more.')
  })
})

test('the list of projects leads instructors to the labs, and nobody else', async () => {
  const { default: ProjectsApp } = await import('../../../src/app/projects/ProjectsApp.vue')
  const open = async () => {
    const page = mount(ProjectsApp, { attachTo: document.body })
    await findByRole(document.body, 'table')
    await flushPromises()
    return page
  }
  // The list of projects does not wait for it.
  let sayWhetherOne: (isOne: boolean) => void = () => undefined
  vi.spyOn(site.stores.labs, 'isInstructor').mockImplementationOnce(() =>
    new Promise((resolve) => { sayWhetherOne = resolve }))
  let page = await open()
  expect(queryByRole(document.body, 'link', { name: 'Labs' })).toBeNull()
  sayWhetherOne(true)
  await vi.waitFor(() => {
    expect(getByRole(document.body, 'link', { name: 'Labs' }).getAttribute('href')).toBe('labs.html')
  })
  page.unmount()
  site.stores.projects.instructors.delete(USER)
  page = await open()
  expect(queryByRole(document.body, 'link', { name: 'Labs' })).toBeNull()
  page.unmount()
})

