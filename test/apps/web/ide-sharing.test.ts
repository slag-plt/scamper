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
import { readStoredConfig, writeStoredConfig } from '../../../src/app/web/ide-config'
import { ideWith, openPageProject } from '../../../src/app/web/page-project'
import { allModalsAnswered } from '../../../src/app/web/composables/use-modals'
import * as FS from '../../../src/fs'
import { setAccount } from '../../../src/fs/account'
import { BrowserProjects } from '../../../src/fs/browser-projects'
import type { Access } from '../../../src/fs/projects'
import { ServerProjects } from '../../../src/fs/server-projects'
import { initialize } from '../../../src/scamper'
import { required } from '../../dom'
import { connectPage } from '../../server/live-page'
import { SCRATCH, USER } from '../../stubs/file-server'
import { letNoSocketThrough, LiveServer } from '../../stubs/live-server'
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
  window.history.replaceState(null, '', '/')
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

/** Leaves no room in the browser for edits that are not saved. */
function fillBrowser() {
  const setItem = localStorage.setItem.bind(localStorage)
  vi.spyOn(localStorage, 'setItem').mockImplementation((key, value) => {
    if (key.includes('unsaved')) throw new Error('No room')
    setItem(key, value)
  })
}

const isLeft = () =>
  vi.waitFor(() => {
    expect(address.leaveFor.mock.calls).toEqual([['projects.html', 'replace']])
  }, { timeout: 5000 })

/** Makes a lab of Hart's, and has `owner` start "lab 3" from it. @returns their ids */
async function startLab(owner: string, instructors = ['hart', 'sam']) {
  const { labs, projects: { instructors: all } } = server.stores
  for (const name of instructors) all.add(name)
  const made = required(await labs.create('hart', 'lab 3', null), 'the lab')
  const { id } = required(await labs.start(owner, made.link ?? ''), 'the project')
  await server.stores.files.write(id, 'main.scm', new TextEncoder().encode('"main"'))
  return { lab: made.id, project: id }
}

describe('a project in a lab', () => {
  test('says at the top which instructors can see it now', async () => {
    const { lab, project } = await startLab(USER)
    await start(project)
    await open('main.scm', '"main"')
    await barSays('Projects/lab 3hart can see thisShare…')
    const { labs, shares } = server.stores
    await labs.addStaff(lab, 'sam')
    await barSays('Projects/lab 3hart and sam can see thisShare…')
    await shares.addLink(project, 'view')
    await shares.follow('Ben', (await shares.sharingOf(project)).links.view ?? '')
    await barSays('Projects/lab 3with Ben · hart and sam can see thisShare…')
    expect(bar().querySelector('.project-people')?.getAttribute('title')).toBe('Ben, hart, sam')
    await labs.removeStaff(lab, 'sam')
    await barSays('Projects/lab 3with Ben · hart can see thisShare…')
    await labs.remove(lab)
    await barSays('Projects/lab 3with BenShare…')
  })

  test('says in the dialog to share it that they need no link', async () => {
    const names = ['cleo', 'dan', 'eve', 'fay']
    const { lab, project } = await startLab(USER, ['hart', ...names])
    await start(project)
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    const dialog = await dialogCalled('Share lab 3')
    const who = getByRole(dialog, 'group', { name: 'Who has it' })
    const says = (text: string) => vi.waitFor(() => {
      expect(who.textContent.replace(/\s+/g, ' ')).toContain(text)
    })
    await says('part of lab 3. Its instructors can see and edit it without a link: hart.')
    for (const name of names) await server.stores.labs.addStaff(lab, name)
    comeBack()
    // Each by name, which the bar has no room for.
    await says('without a link: hart, cleo, dan, eve, and fay.')
    server.stores.projects.instructors.clear()
    comeBack()
    await says('This project is part of lab 3. No instructor can see it now.')
    await barSays('Projects/lab 3lab 3 · no instructor can see this nowShare…')
    await server.stores.labs.remove(lab)
    comeBack()
    await vi.waitFor(() => { expect(who.textContent).not.toContain('part of') })
  })

  test('says so where a file is copied to it, before that is done', async () => {
    const { project } = await startLab(USER)
    await server.put('main.scm', '"main"')
    await start(SCRATCH)
    getByRole(document.body, 'button', { name: 'Actions for main.scm' }).click()
    ;(await findByRole(document.body, 'menuitem', { name: 'Copy to Project…' })).click()
    const dialog = await dialogCalled('Copy to a project')
    const { options } = getByRole<HTMLSelectElement>(dialog, 'combobox')
    expect([...options].find(({ value }) => value === project)?.label)
      .toBe('lab 3 (lab 3, seen by hart)')
  })

  describe('for its instructor', () => {
    let lab: string
    let project: string

    beforeEach(async () => {
      server.stores.projects.instructors.add(USER)
      ;({ lab, project } = await startLab('Ben', ['hart']))
      await server.stores.labs.addStaff(lab, USER)
    })

    test('opens to be edited, although it is not in the list', async () => {
      expect((await new ServerProjects(server.url).list()).map(({ id }) => id)).toEqual([SCRATCH])
      await start(project)
      await barSays('Labs/lab 3/Ben’s project Whoever has this file open sees your name')
      expect(within(bar()).getAllByRole('link').map((link) => link.getAttribute('href')))
        .toEqual(['labs.html', `labs.html?lab=${lab}`])
      await open('main.scm', '"main"')
      type('"ours"')
      await vi.waitFor(async () => {
        expect(await contentsOf(project, 'main.scm')).toBe('"ours"')
      })
      comeBack()
      await flushPromises()
      expect(queryByRole(document.body, 'dialog')).toBeNull()
    })

    test('opens at the file that the link has', async () => {
      await server.stores.files.write(project, 'z.scm', new TextEncoder().encode('"z"'))
      for (const [file, opened] of [['z.scm', '"z"'], ['gone.scm', '']]) {
        window.history.replaceState(null, '', ideWith(project, file))
        await start(project)
        await vi.waitFor(() => { expect(editor().value).toBe(opened) }, { timeout: 5000 })
        // Or a reload would go there again.
        expect(window.location.hash).toBe('')
        unmount?.()
      }
    })

    test('leads back to the lab, once what was typed is saved', async () => {
      await start(project)
      await open('main.scm', '"main"')
      type('"ours"')
      getByRole(bar(), 'link', { name: 'lab 3' }).click()
      await vi.waitFor(() => {
        expect(address.leaveFor.mock.calls).toEqual([[`labs.html?lab=${lab}`]])
      }, { timeout: 5000 })
      expect(await contentsOf(project, 'main.scm')).toBe('"ours"')
    })

    test('is not the one that they come back to', async () => {
      await start(SCRATCH)
      unmount?.()
      await start(project)
      expect(readStoredConfig()?.lastProject).toEqual({ [USER]: SCRATCH })
    })

    test('is not either if they used it last before they ran the lab', async () => {
      await start(SCRATCH)
      unmount?.()
      const config = required(readStoredConfig(), 'what the browser remembers')
      writeStoredConfig({ ...config, lastProject: { [USER]: project } })
      const opened = await openPageProject(new ServerProjects(server.url))
      expect(opened !== 'missing' && opened.project?.id).toBe(SCRATCH)
    })

    test('is left once it is not in the lab, and what was typed last is in Scratch', async () => {
      await start(project)
      await open('main.scm', '"main"')
      vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('Too slow'))
      vi.spyOn(console, 'error').mockReturnValue()
      type('"mine"')
      await server.stores.labs.removeStaff(lab, USER)
      expect(await answer('You do not have lab 3 any more', 'OK'))
        .toContain('It is not in your lab any more, or was deleted.')
      await answer('Your changes are in Scratch', 'OK')
      await isLeft()
      expect(await contentsOf(SCRATCH, 'main.scm')).toBe('"mine"')
    })

    test('is only for looking at after that for one who has a link to view as well', async () => {
      const { shares, labs } = server.stores
      await shares.addLink(project, 'view')
      await shares.follow(USER, (await shares.sharingOf(project)).links.view ?? '')
      await start(project)
      await open('main.scm', '"main"')
      fillBrowser()
      vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('Too slow'))
      vi.spyOn(console, 'error').mockReturnValue()
      type('"mine"')
      await labs.remove(lab)
      expect(await answer('You can only look at lab 3 now', 'OK'))
        .toContain('It is not in your lab any more.')
    })
  })
})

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

  test('says who else has the open file open', async () => {
    await join('Ben', 'view')
    await start('lab')
    await open('main.scm', '"main"')
    const here = { name: 'Also in this file' }
    expect(queryByRole(document.body, 'list', here)).toBeNull()

    const opened = await server.stores.documents.open({ projectId: 'lab', name: 'main.scm' })
    if (typeof opened !== 'object') throw new Error('It is not live')
    server.user = { id: 'Ben', name: 'Ben' }
    const theirs = connectPage(opened.docId, Number(new URL(server.url).port), {}, '?project=lab')
    theirs.provider.setAwarenessField('cursor', null)
    const list = await findByRole(document.body, 'list', here, { timeout: 5000 })
    expect(within(list).getAllByRole('listitem').map((item) => item.textContent.trim()))
      .toEqual(['Ben'])
    theirs.provider.destroy()
    await vi.waitFor(() => { expect(queryByRole(document.body, 'list', here)).toBeNull() })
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
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Ben does not have it by a link any more.') })
    expect(queryByRole(dialog, 'textbox', { name: 'Link to view' })).toBeNull()
    await barSays('Projects/lab 3with Cleo and DanShare…')
    await press(dialog, 'Stop sharing')
    await vi.waitFor(() => { expect(dialog.textContent).toContain('Nobody but you yet.') })
    expect(dialog.textContent).toContain('Nobody has it by a link any more.')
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

describe('a file of Scratch', () => {
  const write = (name: string, contents: string) =>
    server.stores.files.write(SCRATCH, name, new TextEncoder().encode(contents))

  beforeEach(async () => {
    await write('labs/lab1.scm', '(import "helper.scm")\n(load-file "words.txt")')
    await write('labs/helper.scm', '"helper"')
    await write('labs/words.txt', 'a b c')
    await write('labs/notes.txt', 'mine')
    await start(SCRATCH)
  })

  async function openFile() {
    getByRole(document.body, 'button', { name: 'Folder labs' }).click()
    await open('labs/lab1.scm', '(import "helper.scm")\n(load-file "words.txt")')
  }

  /** Opens the file, and asks to share it from the top of the page. */
  async function share() {
    await openFile()
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    return dialogCalled('Share lab1.scm')
  }

  /** @returns the names of what the project has that was made of the file */
  async function madeOf() {
    const made = (await server.stores.projects.list(USER)).find(({ isScratch }) => !isScratch)
    const { id, name } = required(made, 'the project')
    const files = (await server.stores.files.list(id)).map((file) => file.name).sort()
    return { id, name, files }
  }

  /** Has the answer to making a project come late, and then be `after` that. */
  function answerLate(after: (id: string) => string) {
    // eslint-disable-next-line @typescript-eslint/unbound-method -- given its `this` below
    const create = ServerProjects.prototype.create
    vi.spyOn(ServerProjects.prototype, 'create').mockImplementation(
      async function (this: ServerProjects, ...args) {
        const id = await create.apply(this, args)
        await new Promise((resolve) => { setTimeout(resolve, 300) })
        return after(id)
      })
  }

  test('moves into a project of its own, with what it needs', async () => {
    answerLate((id) => id)
    const dialog = await share()
    expect(dialog.textContent).toContain('It gets copies of what lab1.scm imports: helper.scm')
    const box = (name: string) => getByRole<HTMLInputElement>(dialog, 'checkbox', { name })
    expect([box('words.txt').checked, box('notes.txt').checked]).toEqual([true, false])
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()

    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    const { id, name, files } = await madeOf()
    expect([name, files]).toEqual(['lab1', ['helper.scm', 'lab1.scm', 'words.txt']])
    expect(address.leaveFor.mock.calls[0][0]).toContain(`?project=${id}#share=lab1.scm`)
    expect(await contentsOf(SCRATCH, 'labs/lab1.scm')).toBeUndefined()
    expect(await contentsOf(SCRATCH, 'labs/helper.scm')).toBe('"helper"')
    // Nothing says that it was moved in another tab.
    expect(document.querySelector('dialog[open]')).toBeNull()
    expect(document.body.textContent).not.toContain('was moved')
  })

  test('comes along with what was typed last, and with another name for the project', async () => {
    const dialog = await share()
    type('"typed while it came up"')
    const name = getByRole(dialog, 'textbox', { name: 'Name of the project' })
    fireEvent.input(name, { target: { value: ' ' } })
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    expect((await findByRole(dialog, 'alert')).textContent).toBe('A project needs a name.')
    expect(await server.stores.projects.list(USER)).toHaveLength(1)

    fireEvent.input(name, { target: { value: ' Lab 1 ' } })
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    const made = await madeOf()
    expect(made.name).toBe('Lab 1')
    expect(await contentsOf(made.id, 'lab1.scm')).toBe('"typed while it came up"')
  })

  test('stays where it is, and open, if that does not work', async () => {
    const dialog = await share()
    // On another computer.
    await server.stores.files.remove(SCRATCH, 'labs/helper.scm', new Date())
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    expect(await answer('Could not share labs/lab1.scm', 'OK')).toContain('labs/helper.scm')
    await vi.waitFor(() => { expect(editor().value).toContain('(import "helper.scm")') })
    expect(await contentsOf(SCRATCH, 'labs/lab1.scm')).toContain('helper.scm')
    expect(address.leaveFor).not.toHaveBeenCalled()
  })

  test('stays that way beside another one that is open', async () => {
    getByRole(document.body, 'button', { name: 'Folder labs' }).click()
    await open('labs/notes.txt', 'mine')
    getByRole(document.body, 'button', { name: 'Actions for labs/lab1.scm' }).click()
    ;(await findByRole(document.body, 'menuitem', { name: 'Share…' })).click()
    const dialog = await dialogCalled('Share lab1.scm')
    await server.stores.files.remove(SCRATCH, 'labs/helper.scm', new Date())
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    await answer('Could not share labs/lab1.scm', 'OK')
    await new Promise((resolve) => { setTimeout(resolve, 200) })
    expect(editor().value).toBe('mine')
  })

  test('is said to have moved if only the answer was lost', async () => {
    answerLate(() => { throw new Error('the answer was lost') })
    const dialog = await share()
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    expect(await answer('Could not go to lab1', 'OK'))
      .toContain('labs/lab1.scm is in the project lab1 now')
    expect(queryByRole(document.body, 'button', { name: 'Open labs/lab1.scm' })).toBeNull()
    await flushPromises()
    expect(document.querySelector('dialog[open]')).toBeNull()
    expect((await madeOf()).files).toContain('lab1.scm')
  })

  test('may have moved if the connection breaks', async () => {
    const dialog = await share()
    const respond = fetch
    vi.stubGlobal('fetch', async (url: string, init?: RequestInit) => {
      if (init?.method === 'POST') await respond(url, init)
      throw new TypeError('Failed to fetch')
    })
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    expect(await answer('Could not go to lab1', 'OK'))
      .toContain('either still here, or in the project lab1')
  })

  test('stays if it cannot be saved, and so do the edits', async () => {
    const dialog = await share()
    vi.spyOn(console, 'error').mockReturnValue()
    const saving = vi.spyOn(server.stores.documentStore, 'save')
      .mockRejectedValue(new Error('away'))
    type('"not saved"')
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    expect(await answer('Could not save labs/lab1.scm', 'OK')).toContain('still in the editor')
    expect(editor().value).toBe('"not saved"')
    expect(await server.stores.projects.list(USER)).toHaveLength(1)
    saving.mockRestore()
    await vi.waitFor(async () => {
      expect(await contentsOf(SCRATCH, 'labs/lab1.scm')).toBe('"not saved"')
    })
  })

  test('has a dialog of its own, also if one of another was on its way', async () => {
    getByRole(document.body, 'button', { name: 'Folder labs' }).click()
    for (const name of ['labs/notes.txt', 'labs/lab1.scm']) {
      const more = { name: `Actions for ${name}` }
      ;(await findByRole(document.body, 'button', more)).click()
      ;(await findByRole(document.body, 'menuitem', { name: 'Share…' })).click()
    }
    const dialog = await dialogCalled('Share lab1.scm')
    expect(getByRole<HTMLInputElement>(dialog, 'textbox').value).toBe('lab1')
    expect(getByRole<HTMLInputElement>(dialog, 'checkbox', { name: 'words.txt' }).checked)
      .toBe(true)
  })

  test('has nothing else done to it while it moves', async () => {
    answerLate((id) => id)
    const dialog = await share()
    const move = getByRole<HTMLButtonElement>(dialog, 'button', { name: 'Move and Share…' })
    move.click()
    await vi.waitFor(() => { expect(move.textContent.trim()).toBe('Moving…') })
    const cancel = getByRole<HTMLButtonElement>(dialog, 'button', { name: 'Cancel' })
    expect([move.disabled, cancel.disabled]).toEqual([true, true])
    // Beside it, which closes a dialog.
    dialog.click()
    await flushPromises()
    expect(dialog.isConnected).toBe(true)
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledOnce() })
    expect(await server.stores.projects.list(USER)).toHaveLength(2)
  })

  test('is not shared while the server is away, and says so', async () => {
    await openFile()
    vi.stubGlobal('fetch', () => Promise.reject(new TypeError('Failed to fetch')))
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    await answer('Scamper is offline', 'OK')
    await vi.waitFor(() => { expect(queryByRole(document.body, 'dialog')).toBeNull() })
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    expect(await answer('Scamper is offline', 'OK')).toContain('Sharing a file needs')
  })

  test('can be shared from its menu as well, without being open', async () => {
    getByRole(document.body, 'button', { name: 'Folder labs' }).click()
    const more = { name: 'Actions for labs/notes.txt' }
    ;(await findByRole(document.body, 'button', more)).click()
    ;(await findByRole(document.body, 'menuitem', { name: 'Share…' })).click()
    const dialog = await dialogCalled('Share notes.txt')
    getByRole(dialog, 'button', { name: 'Cancel' }).click()
    await flushPromises()
    expect(document.querySelector('dialog[open]')).toBeNull()
    expect(await contentsOf(SCRATCH, 'labs/notes.txt')).toBe('mine')
  })

  test('has to be open to be shared from the top of the page, or its menu', async () => {
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    expect(await answer('Share a file', 'OK')).toContain('Scratch is only for you')
    getByRole(document.body, 'menuitem', { name: 'File' }).click()
    ;(await findByRole(document.body, 'menuitem', { name: 'Share File…' })).click()
    await answer('Share a file', 'OK')
  })
})

describe('a file of Scratch that is saved as a whole', () => {
  const write = (name: string, contents: string) =>
    server.stores.files.write(SCRATCH, name, new TextEncoder().encode(contents))

  beforeEach(async () => {
    letNoSocketThrough()
    await write('lab1.scm', '(import "helper.scm")')
    await write('helper.scm', '"helper"')
    await start(SCRATCH)
  })

  async function share() {
    (await findByRole(document.body, 'button', { name: 'Actions for lab1.scm' })).click()
    ;(await findByRole(document.body, 'menuitem', { name: 'Share…' })).click()
    return dialogCalled('Share lab1.scm')
  }

  test('takes along what was just typed into a file that it imports', async () => {
    await open('helper.scm', '"helper"')
    const dialog = await share()
    type('"better"')
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalled() })
    const made = (await server.stores.projects.list(USER)).find(({ isScratch }) => !isScratch)
    expect(await contentsOf(required(made, 'the project').id, 'helper.scm')).toBe('"better"')
  })

  test('stays if it was changed elsewhere too, for the student to choose', async () => {
    await open('lab1.scm', '(import "helper.scm")')
    const dialog = await share()
    type('"mine"')
    await write('lab1.scm', '"from another computer"')
    getByRole(dialog, 'button', { name: 'Move and Share…' }).click()
    await answer('Changed in two places', 'OK')
    expect(editor().value).toBe('"mine"')
    expect(address.leaveFor).not.toHaveBeenCalled()
    expect(await server.stores.projects.list(USER)).toHaveLength(1)
  })
})

describe('the page after that', () => {
  afterEach(() => { window.history.replaceState(null, '', '/') })

  test('opens the file and asks how to share the project, once', async () => {
    await make(USER)
    window.history.replaceState(null, '', '/?project=lab#share=main.scm')
    await start('lab')
    await dialogCalled('Share lab 3')
    expect(editor().value).toBe('"main"')
    expect(window.location.hash).toBe('')
  })

  test('asks that also if the file is gone', async () => {
    await make(USER)
    window.history.replaceState(null, '', '/?project=lab#share=gone.scm')
    await start('lab')
    await dialogCalled('Share lab 3')
    expect(document.querySelectorAll('dialog[open]')).toHaveLength(1)
  })

  test('is like any other if it is Scratch', async () => {
    await server.put('a.scm', '"mine"')
    window.history.replaceState(null, '', '/#share=a.scm')
    await start(SCRATCH)
    await flushPromises()
    expect(document.querySelector('dialog[open]')).toBeNull()
  })

  test('is like any other for someone who may not share it', async () => {
    await make('grace')
    await join(USER, 'edit')
    window.history.replaceState(null, '', '/?project=lab#share=main.scm')
    await start('lab')
    await flushPromises()
    expect(document.querySelector('dialog[open]')).toBeNull()
  })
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

  test('needs an account for a file of Scratch, too', async () => {
    const scratch = await new BrowserProjects().openScratch()
    await scratch.fs.saveFile('lab.scm', '1')
    await startOn(scratch)
    await open('lab.scm', '1')
    getByRole(bar(), 'button', { name: 'Share…' }).click()
    expect(await answer('Share lab.scm', 'Sign In…')).toContain('Then open lab.scm there')
    await dialogCalled('Sign in to Scamper')
    expect(readStoredConfig()?.localFilesOffered).toBe(false)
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
      'Change Password…', `Sign Out (${session.user?.email ?? ''})`,
    ])
  })

  test('is only for looking at also where files are saved as wholes', async () => {
    await join(USER, 'view')
    letNoSocketThrough()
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
    await join(USER, 'view')
    await start('lab')
    await server.stores.shares.remove('lab')
    comeBack()
    expect(await answer('You do not have lab 3 any more', 'OK'))
      .toContain('Ben does not share it with you any more')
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

  /** Has `change` close the open file, and types something before the page knows why. */
  async function typeAfter(change: () => Promise<unknown>, contents: string) {
    const respond = globalThis.fetch
    const held: (() => void)[] = []
    vi.stubGlobal('fetch', async (input: string, init?: RequestInit) => {
      if (input.endsWith('/projects/lab')) {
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
    letNoSocketThrough()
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
