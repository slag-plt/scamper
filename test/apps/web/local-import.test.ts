import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { activeModal, resolveModal } from '../../../src/app/web/composables/use-modals'
import { readStoredConfig } from '../../../src/app/web/ide-config'
import { offerLocalProjects } from '../../../src/app/web/local-import'
import { setAccount } from '../../../src/fs/account'
import { BROWSER_SCRATCH, BrowserProjects } from '../../../src/fs/browser-projects'
import { OPFSFileSystem } from '../../../src/fs/opfs'
import type { Projects } from '../../../src/fs/projects'
import { ServerProjects } from '../../../src/fs/server-projects'
import { NotSignedInError } from '../../../src/fs/session'
import { required } from '../../dom'
import { BASE_URL, SCRATCH, USER } from '../../stubs/file-server'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../../stubs/opfs'
import { Site } from '../../stubs/site'

// What someone made in this browser is offered to their account when they sign in (#903).

const TITLE = 'Copy your files into your account?'

let locks: FakeLocks
let here: BrowserProjects
let there: ServerProjects

beforeEach(async () => {
  installMemoryStorage()
  installStorage()
  locks = FakeLocks.install()
  Site.install()
  setAccount(USER)
  here = new BrowserProjects()
  there = new ServerProjects(BASE_URL)
  // Which makes it, as the page does before anyone can ask for it by its id.
  await there.openScratch()
})

afterEach(() => {
  while (activeModal.value !== null) resolveModal(false)
  setAccount(null)
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  FakeLocks.uninstall()
  uninstallStorage()
  uninstallMemoryStorage()
})

async function write(projects: Projects, id: string, files: Record<string, string>) {
  const { fs } = required(await projects.open(id), 'the project')
  for (const [name, text] of Object.entries(files)) await fs.saveFile(name, text)
}

async function make(name: string, files: Record<string, string>): Promise<string> {
  const id = await here.create(name)
  await write(here, id, files)
  return id
}

/** @returns the files in the account, by the names of the projects, with some details */
async function inAccount() {
  const found: Record<string, Record<string, string>> = {}
  for (const { id, name, isArchived } of await there.list()) {
    const { fs } = required(await there.open(id), 'the project')
    const files: Record<string, string> = {}
    for (const file of await fs.getFileList()) files[file.name] = await fs.loadFile(file.name)
    found[isArchived ? `${name} (archived)` : name] = files
  }
  return found
}

/** Waits for a message. @returns its title and text, once it is answered with `value` */
async function answer(value: boolean): Promise<string[]> {
  const modal = await vi.waitFor(() => required(activeModal.value, 'a message'))
  resolveModal(value)
  return [modal.title ?? '', modal.message]
}

/** Makes the offer, as the page that lists the projects does unless it shows Scratch. */
const offer = (account = USER, showsScratch = false) =>
  offerLocalProjects(there, account, { showsScratch })

/** Makes the offer. @returns whether it asked nothing */
async function isSilent(account = USER): Promise<boolean> {
  const copied = await offer(account)
  return !copied && activeModal.value === null
}

describe('what is in this browser', () => {
  test('gets to the account, and stays here', async () => {
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1', 'labs/b.scm': '2' })
    const lab = await make('Lab 3', { 'main.scm': '3', 'images/.folder': '' })
    await here.setArchived(await make('Old', { 'old.scm': '4' }), true)
    const made = offer()
    const [title, message] = await answer(true)
    expect(title).toBe(TITLE)
    // Whichever has changed last is first, and both may have in the same moment.
    const both = '(Old and Lab 3|Lab 3 and Old)'
    expect(message).toMatch(new RegExp(`You have 2 files and the projects ${both} saved in this`))
    expect((await answer(true))[1]).toMatch(new RegExp(
      '^Your files are in your project Scratch now.\\s+' +
      `Your account has the projects ${both} now, under Projects.$`))
    expect(await made).toBe(true)
    expect(await inAccount()).toEqual({
      'Scratch': { 'a.scm': '1', 'labs/b.scm': '2' },
      'Lab 3': { 'main.scm': '3', 'images/.folder': '' },
      'Old (archived)': { 'old.scm': '4' },
    })
    const { fs } = required(await here.open(lab), 'the project')
    expect(await fs.loadFile('main.scm')).toBe('3')
    expect(await isSilent()).toBe(true)
  })

  test('is not offered again to whoever does not want it', async () => {
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1' })
    await make('Lab 3', { 'main.scm': '3' })
    const made = offer()
    expect((await answer(false))[1]).toContain('1 file and the project Lab 3')
    expect(await made).toBe(false)
    expect(await inAccount()).toEqual({ Scratch: {} })
    expect([await isSilent(), await isSilent('someone else')]).toEqual([true, true])
  })

  test('is offered once more if the browser has no room to remember the answer', async () => {
    await make('Lab 3', { 'main.scm': '3' })
    const full = vi.spyOn(BrowserProjects.prototype, 'setOffer')
      .mockRejectedValue(new Error('No room'))
    const warn = vi.spyOn(console, 'warn').mockReturnValue()
    const made = offer()
    await answer(false)
    expect(await made).toBe(false)
    expect(warn).toHaveBeenCalledOnce()
    full.mockRestore()
    const again = offer()
    await answer(false)
    await again
    expect(await isSilent()).toBe(true)
  })

  test('is not offered again because it has another name, or was put away', async () => {
    const id = await make('Lab 3', { 'main.scm': '3' })
    const made = offer()
    await answer(false)
    await made
    await here.rename(id, 'Lab three')
    await here.setArchived(id, true)
    expect(await isSilent()).toBe(true)
  })

  test('has no message of its own where one sees it arrive', async () => {
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1' })
    const made = offer(USER, true)
    await answer(true)
    expect(await made).toBe(true)
    expect(activeModal.value).toBeNull()
    expect(await inAccount()).toEqual({ Scratch: { 'a.scm': '1' } })
  })

  test('is not left in the middle without a question', async () => {
    await make('Lab 3', { 'main.scm': '3' })
    const isAsked = () => {
      const event = new Event('beforeunload', { cancelable: true })
      window.dispatchEvent(event)
      return event.defaultPrevented
    }
    const respond = globalThis.fetch
    const asked: boolean[] = []
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => {
      if (init?.method === 'PUT') asked.push(isAsked())
      return respond(input, init)
    })
    const made = offer()
    await vi.waitFor(() => { expect(activeModal.value).not.toBeNull() })
    asked.push(isAsked())
    await answer(true)
    await answer(true)
    await made
    asked.push(isAsked())
    expect(asked).toEqual([false, true, false])
  })

  test('is left out if someone deletes it while the question is open', async () => {
    const id = await make('Lab 3', { 'main.scm': '3' })
    await make('Lab 4', { 'main.scm': '4' })
    const made = offer()
    await vi.waitFor(() => { expect(activeModal.value).not.toBeNull() })
    await here.remove(id)
    await answer(true)
    expect((await answer(true))[1]).toBe('Your account has the project Lab 4 now, under Projects.')
    await made
    expect(await inAccount()).toEqual({ 'Scratch': {}, 'Lab 4': { 'main.scm': '4' } })
  })

  test('is no file that has the name of a folder there', async () => {
    await write(there, SCRATCH, { lab: 'a file', notes: 'another' })
    // The folder notes is empty.
    await write(here, BROWSER_SCRATCH, { 'b.scm': '2', 'notes/.folder': '' })
    // Of an older release, or the check for that would have refused it here too.
    const { fs } = await here.openScratch()
    await fs.saveFile('lab/a.scm', '1')
    const made = offer()
    await answer(true)
    const [title, message] = await answer(true)
    await made
    expect(title).toBe('Some files were not copied')
    expect(message).toContain('lab/a.scm: ')
    expect(message).toContain('notes: notes is a file, not a folder')
    expect(await inAccount())
      .toEqual({ Scratch: { 'lab': 'a file', 'notes': 'another', 'b.scm': '2' } })
  })

  test('is offered by one tab only', async () => {
    await make('Lab 3', { 'main.scm': '3' })
    const close = locks.hold('scamper-offering-files')
    expect(await isSilent()).toBe(true)
    close()
    const made = offer()
    await answer(false)
    await made
  })

  test('is not worth a question if it is nothing', async () => {
    await here.create('Empty')
    expect(await isSilent()).toBe(true)
    // What comes into Scratch later can be from someone else, as before (#357).
    expect(readStoredConfig()?.localFilesOffered).toBe(true)
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1' })
    expect(await isSilent()).toBe(true)
  })

  test('is offered once a project that was empty has files', async () => {
    const id = await here.create('Lab 3')
    await write(here, id, { 'images/.folder': '' })
    expect(await isSilent()).toBe(true)
    await write(here, id, { 'main.scm': '1' })
    const made = offer()
    expect((await answer(false))[1]).toContain('You have the project Lab 3 saved')
    await made
  })

  test('is offered again if a project is made later', async () => {
    expect(await isSilent()).toBe(true)
    await make('Lab 4', { 'main.scm': '4' })
    const made = offer()
    expect((await answer(false))[1]).toContain('You have the project Lab 4 saved')
    await made
  })

  test('never replaces what the account has', async () => {
    await write(there, SCRATCH, { 'a.scm': 'other', 'same.scm': 'same' })
    await write(here, BROWSER_SCRATCH, { 'a.scm': 'mine', 'same.scm': 'same' })
    const made = offer()
    await answer(true)
    const [title, message] = await answer(true)
    await made
    expect(title).toBe('Some copies were renamed')
    expect(message).toContain('a.scm -> a (from this browser).scm')
    expect(await inAccount()).toEqual({ Scratch: {
      'a.scm': 'other', 'a (from this browser).scm': 'mine', 'same.scm': 'same',
    } })
  })

  test('leaves someone new without old patch notes', async () => {
    await isSilent()
    expect(readStoredConfig()?.lastVersionAccessed).toBe(APP_VERSION)
  })
})

describe('a copy that breaks off', () => {
  /** Has the server refuse a file. */
  function refuse(name: string) {
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
      init?.method === 'PUT' && input.includes(name)
        ? Promise.resolve(Response.json({ error: 'Too large' }, { status: 413 }))
        : respond(input, init))
  }

  /** Has the server away from the `n`th file that is saved. */
  function breakAt(n: number) {
    let saved = 0
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => {
      if (init?.method === 'PUT' && ++saved >= n) return Promise.reject(new TypeError('away'))
      return respond(input, init)
    })
    return () => { vi.stubGlobal('fetch', respond) }
  }

  /** Copies until the server is away. @returns the messages from after the question */
  async function copyUntil(n: number): Promise<string[]> {
    const repair = breakAt(n)
    const made = offer()
    const over = vi.fn()
    const failed = expect(made).rejects.toThrow().then(over)
    await answer(true)
    const said: string[] = []
    while (over.mock.calls.length === 0) {
      if (activeModal.value !== null) said.push((await answer(true)).join(': '))
      await new Promise((resolve) => { setTimeout(resolve) })
    }
    await failed
    repair()
    return said
  }

  test('goes on with the same project the next time', async () => {
    await make('Lab 3', { 'a.scm': '1', 'b.scm': '2' })
    expect(await copyUntil(2)).toEqual([])
    expect(await inAccount()).toEqual({ 'Scratch': {}, 'Lab 3': { 'a.scm': '1' } })

    const again = offer()
    expect((await answer(true))[1])
      .toContain('Copying Lab 3 broke off the last time, so your account may have only a part.')
    await answer(true)
    await again
    expect((await there.list()).map(({ name }) => name).sort()).toEqual(['Lab 3', 'Scratch'])
    expect(await inAccount()).toEqual({ 'Scratch': {}, 'Lab 3': { 'a.scm': '1', 'b.scm': '2' } })
    expect(await isSilent()).toBe(true)
  })

  /** Makes two projects, of which the second is copied first, since it changed last. */
  async function makeTwo(files: Record<string, string>) {
    await make('First', { 'a.scm': '1' })
    await new Promise((resolve) => { setTimeout(resolve, 5) })
    await make('Last', files)
  }

  test('has only the rest to do then, and says what is there', async () => {
    await makeTwo({ 'b.scm': '2' })
    expect(await copyUntil(2)).toEqual(
      ['Copied your files: Your account has the project Last now, under Projects.'])
    const again = offer()
    const [, message] = await answer(false)
    expect(message).toContain('You have the project First saved')
    await again
  })

  test('has only the rest to do also if the page was closed', async () => {
    await makeTwo({ 'b.scm': '2' })
    const last = required((await here.list()).find(({ name }) => name === 'Last'), 'the project')
    const respond = globalThis.fetch
    const settled: (boolean | undefined)[] = []
    vi.stubGlobal('fetch', async (input: string, init?: RequestInit) => {
      if (init?.method === 'PUT') settled.push((await here.offerOf(last.id))?.isSettled)
      return respond(input, init)
    })
    const made = offer()
    await answer(true)
    await answer(true)
    await made
    // As its own file is copied, and then that of the other.
    expect(settled).toEqual([false, true])
  })

  test('also says which files are not there', async () => {
    await makeTwo({ 'b.scm': '2', 'big.scm': '3' })
    refuse('big.scm')
    // Of the three that are sent, the first two are of the project that is complete.
    const [said, ...others] = await copyUntil(3)
    expect(said).toContain('Some files were not copied')
    expect(said).toContain('Last/big.scm: ')
    expect(others).toEqual([])
  })

  test('is still offered after "Not now", since it looks complete in the account', async () => {
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1', 'b.scm': '2' })
    await copyUntil(2)
    for (let i = 0; i < 2; i++) {
      const again = offer()
      expect((await answer(false))[1]).toContain('Copying your files broke off the last time')
      await again
    }
    const last = offer()
    await answer(true)
    await answer(true)
    await last
    expect(await inAccount()).toEqual({ Scratch: { 'a.scm': '1', 'b.scm': '2' } })
    expect(await isSilent()).toBe(true)
  })

  test('is left to whoever has begun it', async () => {
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1', 'b.scm': '2' })
    await copyUntil(2)
    await make('Lab 3', { 'a.scm': '1' })
    await copyUntil(1)
    // The rest of Scratch comes after that, and has not even been tried.
    expect(await isSilent('someone else')).toBe(true)
    const again = offer()
    expect((await answer(true))[1]).toMatch(/1 file|2 files/)
    await answer(true)
    await again
    expect(await inAccount())
      .toEqual({ 'Scratch': { 'a.scm': '1', 'b.scm': '2' }, 'Lab 3': { 'a.scm': '1' } })
  })

  test('is one that the end of a session breaks off, too', async () => {
    const id = await make('Lab 3', { 'a.scm': '1', 'b.scm': '2' })
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => init?.method === 'PUT'
      ? Promise.resolve(Response.json({ error: 'Not signed in' }, { status: 401 }))
      : respond(input, init))
    const made = offer()
    const failed = expect(made).rejects.toThrow(NotSignedInError)
    await answer(true)
    await failed
    expect(await here.offerOf(id)).toMatchObject({ isSettled: false })
  })

  test('begins anew if the copy is deleted in the account', async () => {
    const id = await make('Lab 3', { 'a.scm': '1' })
    await here.setOffer(id, { isSettled: false, copy: { account: USER, project: 'deleted' } })
    const made = offer()
    await answer(true)
    await answer(true)
    await made
    expect(await inAccount()).toEqual({ 'Scratch': {}, 'Lab 3': { 'a.scm': '1' } })
  })

  test('leaves no empty project if the browser has no room to remember it', async () => {
    await make('Lab 3', { 'a.scm': '1' })
    await write(here, BROWSER_SCRATCH, { 'b.scm': '2' })
    const full = vi.spyOn(BrowserProjects.prototype, 'setOffer')
      .mockRejectedValue(new Error('No room'))
    const made = offer()
    await answer(true)
    const [title, message] = await answer(true)
    await made
    expect(title).toBe('Some files were not copied')
    expect(message).toContain('The project Lab 3: No room')
    expect(await inAccount()).toEqual({ Scratch: { 'b.scm': '2' } })
    full.mockRestore()
    const again = offer()
    expect((await answer(false))[1]).toContain('You have the project Lab 3 saved')
    await again
  })

  test('goes on past a file that the server does not take', async () => {
    const id = await make('Lab 3', { 'a.scm': '1', 'big.scm': '2', 'c.scm': '3' })
    refuse('big.scm')
    const made = offer()
    await answer(true)
    await vi.waitFor(() => { expect(activeModal.value).not.toBeNull() })
    // Or a page that is closed now would never have said it.
    expect(await here.offerOf(id)).toMatchObject({ isSettled: false })
    const [title, message] = await answer(true)
    await made
    expect(await here.offerOf(id)).toMatchObject({ isSettled: true })
    expect(title).toBe('Some files were not copied')
    expect(message).toMatch(/Lab 3\/big\.scm: /)
    expect(await inAccount()).toEqual({ 'Scratch': {}, 'Lab 3': { 'a.scm': '1', 'c.scm': '3' } })
  })
})

describe('a browser that cannot read its files', () => {
  test('has nothing to offer, but may another time', async () => {
    uninstallStorage()
    expect(await isSilent()).toBe(true)
    installStorage()
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1' })
    const made = offer()
    expect((await answer(false))[1]).toContain('You have 1 file saved')
    await made
  })

  test('offers those that it can read, and the others another time', async () => {
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1' })
    await make('Lab 3', { 'main.scm': '3' })
    const warn = vi.spyOn(console, 'warn').mockImplementation(() => { /* expected */ })
    const list = vi.spyOn(OPFSFileSystem.prototype, 'getFileList')
      .mockRejectedValueOnce(new Error('busy'))
    const texts: string[] = []
    for (let i = 0; i < 2; i++) {
      const made = offer()
      texts.push((await answer(false))[1])
      await made
    }
    expect(texts.map((text) => /You have (.*) saved/.exec(text)?.[1]).sort())
      .toEqual(['1 file', 'the project Lab 3'])
    expect(warn).toHaveBeenCalledOnce()
    list.mockRestore()
    expect(await isSilent()).toBe(true)
  })
})
