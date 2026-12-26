import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { activeModal, resolveModal } from '../../../src/app/web/composables/use-modals'
import { readStoredConfig } from '../../../src/app/web/ide-config'
import { offerLocalProjects } from '../../../src/app/web/local-import'
import { setAccount } from '../../../src/fs/account'
import { BROWSER_SCRATCH, BrowserProjects } from '../../../src/fs/browser-projects'
import { OPFSFileSystem } from '../../../src/fs/opfs'
import type { Projects } from '../../../src/fs/projects'
import { ServerProjects } from '../../../src/fs/server-projects'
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

beforeEach(() => {
  installMemoryStorage()
  installStorage()
  locks = FakeLocks.install()
  Site.install()
  setAccount(USER)
  here = new BrowserProjects()
  there = new ServerProjects(BASE_URL)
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

/** Makes the offer. @returns whether it asked nothing */
async function isSilent(account = USER): Promise<boolean> {
  const copied = await offerLocalProjects(there, account)
  return !copied && activeModal.value === null
}

describe('what is in this browser', () => {
  test('gets to the account, and stays here', async () => {
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1', 'labs/b.scm': '2' })
    const lab = await make('Lab 3', { 'main.scm': '3', 'images/.folder': '' })
    await here.setArchived(await make('Old', { 'old.scm': '4' }), true)
    const offer = offerLocalProjects(there, USER)
    const [title, message] = await answer(true)
    expect(title).toBe(TITLE)
    // Whichever has changed last is first, and both may have in the same moment.
    const both = '(Old and Lab 3|Lab 3 and Old)'
    expect(message).toMatch(new RegExp(`You have 2 files and the projects ${both} saved in this`))
    expect((await answer(true))[1])
      .toMatch(new RegExp(`^Your account has the projects ${both} now, under Projects.$`))
    expect(await offer).toBe(true)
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
    const offer = offerLocalProjects(there, USER)
    expect((await answer(false))[1]).toContain('1 file and the project Lab 3')
    expect(await offer).toBe(false)
    expect(await inAccount()).toEqual({ Scratch: {} })
    expect([await isSilent(), await isSilent('someone else')]).toEqual([true, true])
  })

  test('is offered by one tab only', async () => {
    await make('Lab 3', { 'main.scm': '3' })
    const close = locks.hold('scamper-offering-files')
    expect(await isSilent()).toBe(true)
    close()
    const offer = offerLocalProjects(there, USER)
    await answer(false)
    await offer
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
    const offer = offerLocalProjects(there, USER)
    expect((await answer(false))[1]).toContain('You have the project Lab 3 saved')
    await offer
  })

  test('is offered again if a project is made later', async () => {
    expect(await isSilent()).toBe(true)
    await make('Lab 4', { 'main.scm': '4' })
    const offer = offerLocalProjects(there, USER)
    expect((await answer(false))[1]).toContain('You have the project Lab 4 saved')
    await offer
  })

  test('never replaces what the account has', async () => {
    await write(there, SCRATCH, { 'a.scm': 'other', 'same.scm': 'same' })
    await write(here, BROWSER_SCRATCH, { 'a.scm': 'mine', 'same.scm': 'same' })
    const offer = offerLocalProjects(there, USER)
    await answer(true)
    const [title, message] = await answer(true)
    await offer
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

  test('goes on with the same project the next time', async () => {
    await make('Lab 3', { 'a.scm': '1', 'b.scm': '2' })
    const repair = breakAt(2)
    const offer = offerLocalProjects(there, USER)
    const failed = expect(offer).rejects.toThrow()
    await answer(true)
    await failed
    repair()
    expect(await inAccount()).toEqual({ 'Scratch': {}, 'Lab 3': { 'a.scm': '1' } })

    const again = offerLocalProjects(there, USER)
    await answer(true)
    await answer(true)
    await again
    expect((await there.list()).map(({ name }) => name).sort()).toEqual(['Lab 3', 'Scratch'])
    expect(await inAccount()).toEqual({ 'Scratch': {}, 'Lab 3': { 'a.scm': '1', 'b.scm': '2' } })
    expect(await isSilent()).toBe(true)
  })

  test('has only the rest to do then', async () => {
    await make('First', { 'a.scm': '1' })
    await new Promise((resolve) => { setTimeout(resolve, 5) })
    await make('Last', { 'b.scm': '2' })
    // The last changed is the first in the list.
    const repair = breakAt(2)
    const offer = offerLocalProjects(there, USER)
    const failed = expect(offer).rejects.toThrow()
    await answer(true)
    await failed
    repair()
    const again = offerLocalProjects(there, USER)
    const [, message] = await answer(false)
    expect(message).toContain('You have the project First saved')
    await again
  })

  test('begins anew in another account, or if the copy is deleted there', async () => {
    const id = await make('Lab 3', { 'a.scm': '1' })
    for (const copy of [
      { account: 'someone else', project: 'theirs' },
      { account: USER, project: 'deleted' },
    ]) {
      await here.setOffer(id, { isSettled: false, copy })
      const offer = offerLocalProjects(there, USER)
      await answer(true)
      await answer(true)
      await offer
    }
    expect((await there.list()).map(({ name }) => name).sort())
      .toEqual(['Lab 3', 'Lab 3', 'Scratch'])
  })

  test('goes on past a file that the server does not take', async () => {
    await make('Lab 3', { 'a.scm': '1', 'big.scm': '2', 'c.scm': '3' })
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
      init?.method === 'PUT' && input.includes('big.scm')
        ? Promise.resolve(Response.json({ error: 'Too large' }, { status: 413 }))
        : respond(input, init))
    const offer = offerLocalProjects(there, USER)
    await answer(true)
    const [title, message] = await answer(true)
    await offer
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
    const offer = offerLocalProjects(there, USER)
    expect((await answer(false))[1]).toContain('You have 1 file saved')
    await offer
  })

  test('offers those that it can read, and the others another time', async () => {
    await write(here, BROWSER_SCRATCH, { 'a.scm': '1' })
    await make('Lab 3', { 'main.scm': '3' })
    const warn = vi.spyOn(console, 'warn').mockImplementation(() => { /* expected */ })
    const list = vi.spyOn(OPFSFileSystem.prototype, 'getFileList')
      .mockRejectedValueOnce(new Error('busy'))
    const texts: string[] = []
    for (let i = 0; i < 2; i++) {
      const offer = offerLocalProjects(there, USER)
      texts.push((await answer(false))[1])
      await offer
    }
    expect(texts.map((text) => /You have (.*) saved/.exec(text)?.[1]).sort())
      .toEqual(['1 file', 'the project Lab 3'])
    expect(warn).toHaveBeenCalledOnce()
    list.mockRestore()
    expect(await isSilent()).toBe(true)
  })
})
