import { flushPromises, mount } from '@vue/test-utils'
import {
  findByRole,
  fireEvent,
  getByRole,
  queryByRole,
  within,
} from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { allModalsAnswered } from '../../../src/app/web/composables/use-modals'
import * as FS from '../../../src/fs'
import { setAccount } from '../../../src/fs/account'
import { BrowserProjects } from '../../../src/fs/browser-projects'
import type { Access } from '../../../src/fs/projects'
import { ServerProjects } from '../../../src/fs/server-projects'
import { initialize } from '../../../src/scamper'
import { required } from '../../dom'
import { SCRATCH, USER } from '../../stubs/file-server'
import { LiveServer } from '../../stubs/live-server'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../../stubs/opfs'

// The IDE on a project that several people have (#903), with the server's own code at the
// other end. Following a link is the business of the page with the list of projects.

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
  canSignIn: true,
  restart: vi.fn(),
}))
vi.mock('../../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: { signOut: () => Promise.resolve({ error: null }) },
    methods: { password: session.canSignIn },
    user: session.user,
  }),
  usesServerFiles: () => session.user !== null,
  restart: session.restart,
}))
const address = vi.hoisted(() => ({ leaveFor: vi.fn() }))
vi.mock('../../../src/app/web/page-project', async (original) => ({
  ...await original<object>(),
  leaveFor: address.leaveFor,
}))

await initialize()

let server: LiveServer
let unmount: (() => void) | undefined

beforeEach(async () => {
  installMemoryStorage()
  FakeLocks.install()
  setAccount(USER)
  session.user = { id: USER, name: 'Ada', email: 'ada@example.edu' }
  session.canSignIn = true
  server = await LiveServer.start()
})

afterEach(async () => {
  unmount?.()
  unmount = undefined
  Connectivity.stop()
  setAccount(null)
  await server.stop()
  address.leaveFor.mockClear()
  session.restart.mockClear()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  FakeLocks.uninstall()
  uninstallMemoryStorage()
})

/** Opens the IDE on the project `id`. */
async function start(id: string) {
  await startOn(required(await new ServerProjects(server.url).open(id), 'the project'))
}

async function startOn(files: FS.Backend) {
  FS.setBackend(files)
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await vi.waitFor(() => {
    expect(document.querySelector<HTMLElement>('.loading')?.style.display).toBe('none')
  })
}

/** Makes the project "lab 3" of `owner`, with one file. */
async function make(owner: string) {
  await server.stores.projects.create({ id: 'lab', ownerId: owner, name: 'lab 3' })
  await server.stores.files.write('lab', 'main.scm', new TextEncoder().encode('"main"'))
}

/** Has `user` become a member of it. */
async function join(user: string, access: Access) {
  const { shares } = server.stores
  await shares.addLink('lab', access)
  const link = (await shares.sharingOf('lab')).links[access]
  await shares.follow(user, required(link, 'the link'))
}

const contentsOf = async (project: string, name: string) => {
  const bytes = await server.stores.files.read(project, name)
  return bytes && new TextDecoder().decode(bytes)
}
const bar = () => getByRole(document.body, 'navigation', { name: 'Project' })
const barSays = (text: string) =>
  vi.waitFor(() => { expect(bar().textContent).toBe(text) }, { timeout: 5000 })
const editor = () =>
  getByRole<HTMLTextAreaElement>(document.body, 'textbox', { name: 'Source code' })

async function open(name: string, contents: string) {
  (await findByRole(document.body, 'button', { name: `Open ${name}` })).click()
  await vi.waitFor(() => {
    expect(editor().value).toBe(contents)
    expect(document.querySelector(`[data-file="${name}"] .selected`)).not.toBeNull()
  })
}

/** The status bar gets that from the same place as the editor. */
const isReadOnly = () => { expect(document.body.textContent).toContain('Read-only') }

function type(contents: string) {
  fireEvent.input(editor(), { target: { value: contents } })
}

const dialogCalled = (title: string) =>
  findByRole(document.body, 'dialog', { name: title }, { timeout: 5000 })

/** Answers the dialog called `title`, and @returns what it said. */
async function answer(title: string, button: string) {
  const dialog = await dialogCalled(title)
  const text = dialog.textContent
  getByRole(dialog, 'button', { name: button }).click()
  await flushPromises()
  return text
}

async function press(dialog: HTMLElement, name: string) {
  const button = await findByRole<HTMLButtonElement>(dialog, 'button', { name })
  await vi.waitFor(() => { expect(button.disabled).toBe(false) })
  button.click()
}

/** Has someone come back to the page, which then looks for what is new. */
const comeBack = () => window.dispatchEvent(new Event('focus'))

const isLeft = () =>
  vi.waitFor(() => {
    expect(address.leaveFor.mock.calls).toEqual([['projects.html', 'replace']])
  }, { timeout: 5000 })

describe('one\'s own project', () => {
  beforeEach(async () => { await make(USER) })

  /** Opens the dialog that says who has it. */
  async function share() {
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    return dialogCalled('Share lab 3')
  }

  test('gets a link, and says who has followed it at once', async () => {
    await start('lab')
    await open('main.scm', '"main"')
    await barSays('Projects/lab 3Share…')
    const dialog = await share()
    const toEdit = getByRole(dialog, 'group', { name: 'Link to edit' })
    await press(toEdit, 'Create link')
    const field = await findByRole<HTMLInputElement>(toEdit, 'textbox')
    const url = new URL(field.value)
    expect(url.origin + url.pathname).toBe(`${window.location.origin}/projects.html`)

    await server.stores.shares.follow('Ben', url.searchParams.get('join') ?? '')
    await barSays('Projects/lab 3with BenShare…')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Ben can edit') })
    // Which nobody asked for, so what was done last is still said.
    expect(getByRole(dialog, 'status').textContent).toBe('The link is ready.')
  })

  test('has a dialog that no late answer changes back', async () => {
    await join('Ben', 'edit')
    await start('lab')
    const dialog = await share()
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Ben can edit') })
    const respond = globalThis.fetch
    const held: (() => void)[] = []
    vi.stubGlobal('fetch', async (input: string, init?: RequestInit) => {
      const response = await respond(input, init)
      const isQuestion = input.endsWith('/sharing') && init?.method === 'GET'
      if (isQuestion) await new Promise<void>((resolve) => { held.push(resolve) })
      return response
    })
    comeBack()
    await vi.waitFor(() => { expect(held).toHaveLength(1) })
    await press(dialog, 'Remove Ben')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Nobody but you yet.') })
    held[0]()
    await flushPromises()
    expect(dialog.textContent).toContain('Nobody but you yet.')
  })

  test('is taken from one person, which ends the links, and then from all', async () => {
    for (const name of ['Ben', 'Cleo', 'Dan']) await join(name, 'view')
    await start('lab')
    await barSays('Projects/lab 3with Ben, Cleo, and DanShare…')
    const dialog = await share()
    await press(dialog, 'Remove Ben')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Ben does not have it any more.') })
    expect(queryByRole(dialog, 'textbox', { name: 'Link to view' })).toBeNull()
    await barSays('Projects/lab 3with Cleo and DanShare…')
    await press(dialog, 'Stop sharing')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Nobody but you yet.') })
    await barSays('Projects/lab 3Share…')
    expect(await server.stores.shares.sharingOf('lab')).toEqual({ links: {}, members: [] })
  })

  test('has a link that ends alone', async () => {
    await join('Ben', 'edit')
    await start('lab')
    const dialog = await share()
    await press(dialog, 'End link')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('The link has ended.') })
    expect(await server.stores.shares.sharingOf('lab')).toMatchObject({
      links: {}, members: [{ id: 'Ben' }],
    })
  })

  test('has a link that is copied', async () => {
    const writeText = vi.fn((_: string) => Promise.resolve())
    vi.stubGlobal('navigator', Object.assign(navigator, { clipboard: { writeText } }))
    await join('Ben', 'edit')
    await start('lab')
    const dialog = await share()
    await press(dialog, 'Copy')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('The link is copied.') })
    const { links: { edit } } = await server.stores.shares.sharingOf('lab')
    expect(writeText.mock.calls).toEqual(
      [[`${window.location.origin}/projects.html?join=${edit ?? ''}`]])

    writeText.mockRejectedValue(new Error('not allowed'))
    await press(dialog, 'Copy')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Select it to copy it.') })
  })

  test('says so if nobody can tell who has it', async () => {
    await start('lab')
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => input.endsWith('/sharing')
      ? Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 }))
      : respond(input, init))
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    expect(await answer('Could not share the project', 'OK')).toContain('It broke')
    await vi.waitFor(() => { expect(queryByRole(document.body, 'dialog')).toBeNull() })
  })

  test('says so if a change does not work, also once the dialog is closed', async () => {
    await join('Ben', 'edit')
    await start('lab')
    const dialog = await share()
    const respond = globalThis.fetch
    const held: (() => void)[] = []
    vi.stubGlobal('fetch', async (input: string, init?: RequestInit) => {
      if (init?.method !== 'DELETE') return respond(input, init)
      await new Promise<void>((resolve) => { held.push(resolve) })
      return Response.json({ error: 'It broke' }, { status: 500 })
    })
    await press(dialog, 'End link')
    await vi.waitFor(() => { expect(held).toHaveLength(1) })
    held[0]()
    expect(await answer('Could not share the project', 'OK')).toContain('It broke')
    expect(getByRole(dialog, 'status').textContent).toBe('That did not work.')

    await press(dialog, 'Stop sharing')
    getByRole(dialog, 'button', { name: 'Done' }).click()
    await vi.waitFor(() => { expect(held).toHaveLength(2) })
    held[1]()
    expect(await answer('Could not share the project', 'OK')).toContain('It broke')
  })

  test('is not shared while the server is away, and says so each time', async () => {
    await start('lab')
    vi.stubGlobal('fetch', () => Promise.reject(new TypeError('Failed to fetch')))
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    await answer('Scamper is offline', 'OK')
    await vi.waitFor(() => { expect(queryByRole(document.body, 'dialog')).toBeNull() })
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    expect(await answer('Scamper is offline', 'OK')).toContain('Sharing a project needs')
  })

  test('has another name once someone has renamed it elsewhere', async () => {
    await start('lab')
    await server.stores.projects.rename('lab', 'lab three')
    comeBack()
    await barSays('Projects/lab threeShare…')
  })

  test('is left once it is deleted elsewhere', async () => {
    await start('lab')
    await open('main.scm', '"main"')
    await server.stores.documents.removeProject('lab')
    expect(await answer('You do not have lab 3 any more', 'OK')).toContain('It was deleted')
    await isLeft()
  })
})

test('Scratch is not for sharing', async () => {
  await start(SCRATCH)
  await barSays('Projects/Scratch')
})

describe('a project of this browser', () => {
  beforeEach(() => {
    session.user = null
    setAccount(null)
    installStorage()
  })
  afterEach(() => { uninstallStorage() })

  async function startHere() {
    const here = new BrowserProjects()
    const id = await here.create('lab 4')
    // As if someone had said no to copying it before.
    await here.setOffer(id, { isSettled: true })
    await startOn(required(await here.open(id), 'the project'))
    return { here, id }
  }

  test('needs an account to be shared, and is offered to be copied there', async () => {
    const { here, id } = await startHere()
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    await answer('Share lab 4', 'Cancel')
    expect(await here.offerOf(id)).toEqual({ isSettled: true })

    getByRole(bar(), 'button', { name: 'Share…' }).click()
    expect(await answer('Share lab 4', 'Sign In…')).toContain('Then open lab 4 there')
    await dialogCalled('Sign in to Scamper')
    expect(await here.offerOf(id)).toEqual({ isSettled: false })
  })

  test('goes on being copied to where a copy was begun', async () => {
    const { here, id } = await startHere()
    const copy = { account: 'u1', project: 'p1' }
    await here.setOffer(id, { isSettled: false, copy })
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    await answer('Share lab 4', 'Sign In…')
    await dialogCalled('Sign in to Scamper')
    expect(await here.offerOf(id)).toEqual({ isSettled: false, copy })
  })

  test('is not for sharing where there are no accounts', async () => {
    session.canSignIn = false
    await startHere()
    await barSays('Projects/lab 4')
  })
})

describe('a project of someone else', () => {
  beforeEach(async () => { await make('Ben') })

  /** @returns what is in a menu, with a * at what cannot be picked */
  async function itemsOf(opener: HTMLElement) {
    opener.click()
    const menu = await findByRole(document.body, 'menu')
    const items = within(menu).getAllByRole('menuitem').map((item) => {
      const isDisabled = item.getAttribute('aria-disabled') === 'true'
      return `${item.querySelector('.label')?.textContent ?? ''}${isDisabled ? '*' : ''}`
    })
    opener.click()
    return items
  }

  test('says whose it is, and is not for sharing', async () => {
    await join(USER, 'edit')
    await start('lab')
    await barSays('Projects/lab 3from Ben')
    await open('main.scm', '"main"')
    type('"ours"')
    await vi.waitFor(async () => { expect(await contentsOf('lab', 'main.scm')).toBe('"ours"') })
  })

  test('is only for looking at if that is what one may do', async () => {
    await server.stores.files.write('lab', 'sub/one.scm', new Uint8Array())
    await join(USER, 'view')
    await start('lab')
    await barSays('Projects/lab 3from Ben, view only')
    await open('main.scm', '"main"')
    isReadOnly()
    // As there is for a file that cannot be edited by anyone.
    expect(queryByRole(document.body, 'dialog')).toBeNull()

    for (const name of ['Create file', 'Create folder', 'Upload file', 'File history']) {
      expect(getByRole<HTMLButtonElement>(document.body, 'button', { name }).disabled).toBe(true)
    }
    expect(await itemsOf(getByRole(document.body, 'button', { name: 'Actions for main.scm' })))
      .toEqual(['Rename…*', 'Move to…*', 'Duplicate…*', 'Copy to Project…', 'Download',
        'History…*', 'Delete*'])
    const inFolder = await itemsOf(getByRole(document.body, 'button', { name: 'Actions for sub' }))
    expect(inFolder.filter((item) => !item.endsWith('*'))).toEqual([])
    const inFile = await itemsOf(getByRole(document.body, 'menuitem', { name: 'File' }))
    expect(inFile.filter((item) => !item.endsWith('*'))).toEqual([
      'Copy to Project…', 'Download', 'Close File', 'Export All as Zip…', 'All Projects',
      `Sign Out (${session.user?.email ?? ''})`,
    ])
  })

  test('is only for looking at also where files are saved as wholes', async () => {
    await join(USER, 'view')
    await server.switchOff()
    await start('lab')
    await open('main.scm', '"main"')
    isReadOnly()
  })

  test('takes no files that are dropped if it is only for looking at', async () => {
    await join(USER, 'view')
    await start('lab')
    const drawer = required(document.querySelector('.ide-sidebar'), 'the drawer')
    const event = new Event('dragover', { bubbles: true, cancelable: true })
    const data = { types: ['Files'], dropEffect: 'copy' }
    drawer.dispatchEvent(Object.assign(event, { dataTransfer: data }))
    expect(data.dropEffect).toBe('none')
  })

  const keptEdits = () =>
    Object.keys(localStorage).filter((key) => key.startsWith('scamper-unsaved:'))

  test('is left once one is removed from it, at once if a file is open', async () => {
    await join(USER, 'edit')
    await start('lab')
    await open('main.scm', '"main"')
    await server.stores.shares.remove('lab', USER)
    expect(await answer('You do not have lab 3 any more', 'OK'))
      .toContain('Ben does not share it with you any more')
    await isLeft()
    expect(keptEdits()).toEqual([])
    expect(await server.stores.files.list(SCRATCH)).toEqual([])
  })

  test('is left once one is removed from it, and comes back to the page', async () => {
    await join(USER, 'edit')
    await start('lab')
    await server.stores.shares.remove('lab')
    comeBack()
    await answer('You do not have lab 3 any more', 'OK')
    await isLeft()
  })

  test('is left once something fails because of that', async () => {
    await join(USER, 'edit')
    await start('lab')
    await server.stores.shares.remove('lab')
    getByRole(document.body, 'button', { name: 'Create file' }).click()
    const dialog = await dialogCalled('New file')
    fireEvent.input(getByRole(dialog, 'textbox'), { target: { value: 'new.scm' } })
    fireEvent.submit(required(dialog.querySelector('form'), 'the form'))
    await answer('Could not create new.scm', 'OK')
    await answer('You do not have lab 3 any more', 'OK')
    await isLeft()
  })

  /** Removes whoever is signed in just before what they type gets through. */
  async function removeWhileTyping() {
    await join(USER, 'edit')
    await start('lab')
    await open('main.scm', '"main"')
    // So that it is not stored before that.
    vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('Too slow'))
    vi.spyOn(console, 'error').mockReturnValue()
    type('"mine"')
    await server.stores.shares.remove('lab', USER)
  }

  test('leaves what was typed last in Scratch', async () => {
    await server.put('main.scm', '"another"')
    await removeWhileTyping()
    expect(await answer('You do not have lab 3 any more', 'OK')).toContain('Ben')
    expect(address.leaveFor).not.toHaveBeenCalled()
    expect(await answer('Your changes are in Scratch', 'OK'))
      .toContain('main (from this browser).scm, in your own project Scratch')
    await isLeft()
    expect(await contentsOf(SCRATCH, 'main (from this browser).scm')).toBe('"mine"')
    expect(await contentsOf(SCRATCH, 'main.scm')).toBe('"another"')
  })

  /** Leaves no room in the browser for edits that are not saved. */
  function fillBrowser() {
    const setItem = localStorage.setItem.bind(localStorage)
    vi.spyOn(localStorage, 'setItem').mockImplementation((key, value) => {
      if (key.includes('unsaved')) throw new Error('No room')
      setItem(key, value)
    })
  }

  /** Has `change` close the open file, and types something before the page knows why. */
  async function typeAfter(change: () => Promise<unknown>, contents: string) {
    const respond = globalThis.fetch
    const held: (() => void)[] = []
    vi.stubGlobal('fetch', async (input: string, init?: RequestInit) => {
      if (input.endsWith('/projects')) {
        await new Promise<void>((resolve) => { held.push(resolve) })
      }
      return respond(input, init)
    })
    await change()
    await vi.waitFor(() => { expect(held).toHaveLength(1) }, { timeout: 5000 })
    type(contents)
    vi.stubGlobal('fetch', respond)
    held[0]()
  }

  const remove = () => server.stores.shares.remove('lab', USER)

  test.each([
    ['nothing', undefined],
    ['something', '"mine"'],
  ])('leaves what is typed as it goes in Scratch, with %s unsaved before', async (_, before) => {
    await join(USER, 'edit')
    await start('lab')
    await open('main.scm', '"main"')
    if (before !== undefined) {
      vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('Too slow'))
      vi.spyOn(console, 'error').mockReturnValue()
      type(before)
    }
    await typeAfter(remove, '"mine and more"')
    await answer('You do not have lab 3 any more', 'OK')
    await answer('Your changes are in Scratch', 'OK')
    await isLeft()
    expect(await contentsOf(SCRATCH, 'main.scm')).toBe('"mine and more"')
    expect(keptEdits()).toEqual([])
  })

  test('leaves what was typed last in Scratch also where files are saved as wholes', async () => {
    await join(USER, 'edit')
    await server.switchOff()
    await start('lab')
    await open('main.scm', '"main"')
    type('"mine"')
    await remove()
    comeBack()
    await answer('You do not have lab 3 any more', 'OK')
    await answer('Your changes are in Scratch', 'OK')
    await isLeft()
    expect(await contentsOf(SCRATCH, 'main.scm')).toBe('"mine"')
  })

  test.each([
    ['is lost', 'You do not have lab 3 any more', remove],
    ['is only for looking at', 'You can only look at lab 3 now', async () => {
      await server.stores.sharingStore.remove('lab', USER)
      await join(USER, 'view')
    }],
  ])('stays open if it %s and what is typed then has no room', async (_, title, change) => {
    await join(USER, 'edit')
    await start('lab')
    await open('main.scm', '"main"')
    fillBrowser()
    await typeAfter(change, '"mine"')
    expect(await answer(title, 'OK')).toContain('Please copy them from the editor')
    comeBack()
    await flushPromises()
    await allModalsAnswered()
    expect(editor().value).toBe('"mine"')
    expect([address.leaveFor.mock.calls, session.restart.mock.calls]).toEqual([[], []])
  })

  test('is not left if what was typed last is only in the editor', async () => {
    fillBrowser()
    await removeWhileTyping()
    expect(await answer('You do not have lab 3 any more', 'OK'))
      .toContain('Please copy them from the editor')
    comeBack()
    await flushPromises()
    await allModalsAnswered()
    expect(editor().value).toBe('"mine"')
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test.each<[Access, Access]>([
    ['edit', 'view'],
    ['view', 'edit'],
  ])('is loaded again once one may %s it and then %s it', async (before, after) => {
    await join(USER, before)
    await start('lab')
    await open('main.scm', '"main"')
    await server.stores.sharingStore.remove('lab', USER)
    await join(USER, after)
    await vi.waitFor(() => { expect(session.restart.mock.calls).toEqual([[true]]) }, { timeout: 5000 })
  })

  test('is not left while the server is away', async () => {
    await join(USER, 'edit')
    await start('lab')
    const real = fetch
    vi.stubGlobal('fetch', () => Promise.reject(new TypeError('Failed to fetch')))
    comeBack()
    await flushPromises()
    expect(bar().textContent).toBe('Projects/lab 3from Ben')
    expect(address.leaveFor).not.toHaveBeenCalled()
    vi.stubGlobal('fetch', real)
  })
})
