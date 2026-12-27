import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { WebSocket as AnySocket } from 'ws'
import { Awareness } from 'y-protocols/awareness'

import * as Connectivity from '../../../src/app/web/connectivity'
import { FileSession } from '../../../src/app/web/file-session'
import type { LiveSocket } from '../../../src/app/web/live-document'
import { LiveFiles } from '../../../src/app/web/live-files'
import { Turns } from '../../../src/app/web/turns'
import { bringBack, UnsavedEdits } from '../../../src/app/web/unsaved-edits'
import { serverBackend } from '../../../src/fs'
import { setAccount } from '../../../src/fs/account'
import type { OpenProject } from '../../../src/fs/backend'
import { NotSignedInError } from '../../../src/fs/session'
import { editTo } from '../../../src/live/text'
import { MAX_LENGTH } from '../../../server/src/documents'
import { required } from '../../dom'
import { SCRATCH, USER } from '../../stubs/file-server'
import { LiveServer } from '../../stubs/live-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

// Files that are edited live (#902): the session and the client that the IDE uses, with
// the server's own code at the other end of a real socket.

let server: LiveServer
let pages: Page[]

/** A page of the IDE, without the IDE. */
class Page {
  readonly said: string[] = []
  isSignedOut = false
  readonly live: LiveFiles
  readonly session: FileSession
  readonly unsaved = new UnsavedEdits(USER, `visit ${pages.length}`)

  constructor(project?: OpenProject) {
    const backend = serverBackend(server.url, project)
    this.live = new LiveFiles(server.url, backend, () => this.said.push('signed out'))
    this.session = new FileSession(backend, {
      liveFiles: this.live,
      onSaveError: ({ message }) => this.said.push(message),
      onKeptBoth: (filename, copy) => this.said.push(`${filename} is now ${copy}`),
      onEnded: ({ name, isDeleted }) =>
        this.said.push(`${name} ${isDeleted ? 'is deleted' : 'is not live any more'}`),
      canSave: () => !this.isSignedOut,
      autosaveIntervalMs: 50,
      unsavedEdits: this.unsaved,
    })
    pages.push(this)
  }

  static async open(name: string, project?: OpenProject): Promise<Page> {
    const page = new Page(project)
    await page.open(name)
    return page
  }

  open(name: string): Promise<void> {
    return this.session.switchTo(name, () => undefined)
  }

  get file() {
    return required(this.session.getOpenFile(), 'an open file')
  }

  get text(): string {
    return this.file.text.toJSON()
  }

  type(contents: string) {
    editTo(this.file.text, contents)
  }

  get socket(): LiveSocket {
    return Reflect.get(this.live, 'socket') as LiveSocket
  }

  /** Whether the file is saved as a whole although it was opened live. */
  get isWhole(): boolean {
    return Reflect.get(this.file, 'whole') !== null
  }

  get isConnected(): boolean {
    return Reflect.get(this.file, 'isConnected') as boolean
  }

  /** Loses the connection, until `connect`. */
  async disconnect() {
    this.socket.disconnect()
    await vi.waitFor(() => { expect(this.isConnected).toBe(false) })
  }

  connect() {
    void this.socket.connect()
  }

  close() {
    this.session.getOpenFile()?.close()
    this.live.close()
  }

  /** Saves the edits that pages closed before this one had not. */
  async bringBack() {
    const outcomes = []
    for (const edits of this.unsaved.earlier()) {
      outcomes.push(await bringBack(serverBackend(server.url), this.live, edits))
      this.unsaved.drop(edits.key)
    }
    return outcomes
  }
}

beforeEach(async () => {
  pages = []
  installMemoryStorage()
  server = await LiveServer.start()
  await server.put('lab.scm', 'one')
})

afterEach(async () => {
  for (const page of pages) page.close()
  vi.restoreAllMocks()
  vi.useRealTimers()
  await server.stop()
  vi.unstubAllGlobals()
  uninstallMemoryStorage()
})

/** Waits until all of `opened` show `expected`, and know that it is stored. */
const allSaved = (expected: string, ...opened: Page[]) =>
  vi.waitFor(() => {
    for (const { file, text } of opened) {
      expect([text, file.state]).toEqual([expected, 'saved'])
    }
  }, { timeout: 5000 })

const sleep = (ms: number) => new Promise((resolve) => setTimeout(resolve, ms))

/** Has saves of whole files take longer to get there, and answers to come back. */
function slowDown({ saves = 0, answers = 0 }) {
  const real = fetch
  vi.stubGlobal('fetch', async (url: string, init?: RequestInit) => {
    if (init?.method === 'PUT') await sleep(saves)
    const response = await real(url, init)
    await sleep(answers)
    return response
  })
}

const NOT_LIVE = 'lab.scm is not live any more'
const COPY = 'lab (from this browser).scm'

const versionsOf = async (name: string) => {
  const { history } = server.stores
  const { snapshots } = await history.index(SCRATCH, name)
  return Promise.all(snapshots.map(({ id }) => history.read(SCRATCH, name, id)))
}

describe('an open file', () => {
  test('has its text at once, and nothing to save', async () => {
    const page = await Page.open('lab.scm')
    expect([page.text, page.file.state, page.file.access]).toEqual(['one', 'saved', 'edit'])
  })

  test('sends each edit, and says when it is stored', async () => {
    const [here, there] = [await Page.open('lab.scm'), await Page.open('lab.scm')]
    here.type('one, two')
    expect(here.file.state).toBe('saving')
    await allSaved('one, two', here, there)
    expect(await server.files()).toEqual({ 'lab.scm': 'one, two' })
  })

  test.each([
    ['its text', (isStored: boolean) => !isStored],
    ['what is stored of it', (isStored: boolean) => isStored],
  ])('is not open before %s has arrived', async (_, isLate) => {
    vi.stubGlobal('WebSocket', class extends WebSocket {
      addEventListener(type: string, listener: EventListenerOrEventListenerObject) {
        super.addEventListener(type, type !== 'message' ? listener : (event: Event) => {
          const { data } = event as MessageEvent<ArrayBuffer>
          const isStored = Buffer.from(data).includes('"stored"')
          setTimeout(() => { (listener as EventListener)(event) }, isLate(isStored) ? 100 : 0)
        })
      }
    })
    const page = await Page.open('lab.scm')
    expect(page.text).toBe('one')

    // Which it needs, to save the file as a whole without taking it for another.
    await page.disconnect()
    page.type('two')
    await server.switchOff()
    page.connect()
    await allSaved('two', page)
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  test('is as others left it, however soon it is opened again', async () => {
    const page = await Page.open('lab.scm')
    page.type('two')
    await page.open('lab.scm')
    expect(page.text).toBe('two')
    page.type('three')
    await allSaved('three', page)
  })

  test('is opened again if something is typed in the one before it', async () => {
    const page = await Page.open('lab.scm')
    await server.put('other.scm', 'other')
    const open = page.live.open.bind(page.live)
    vi.spyOn(page.live, 'open').mockImplementationOnce(async (...args) => {
      const file = await open(...args)
      page.type('two')
      return file
    })
    await page.open('other.scm')
    expect(await server.files()).toEqual({ 'lab.scm': 'two', 'other.scm': 'other' })
    // The first of the two does not stay open.
    expect(page.socket.configuration.providerMap.size).toBe(1)
  })

  test('is stored when that is asked for, without waiting', async () => {
    const page = await Page.open('lab.scm')
    page.type('two')
    expect(await page.file.settled()).toBe(true)
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  test('is stored with what is typed meanwhile', async () => {
    const { documentStore } = server.stores
    const save = documentStore.save.bind(documentStore)
    documentStore.save = (...args) => sleep(50).then(() => save(...args))
    const page = await Page.open('lab.scm')
    page.type('two')
    const settled = page.file.settled()
    await sleep(20)
    page.type('three')
    expect(await settled).toBe(true)
    expect(await server.files()).toEqual({ 'lab.scm': 'three' })
  })

  test('has a version of each time that it is pinned', async () => {
    const page = await Page.open('lab.scm')
    page.type('two')
    expect(await page.file.pin()).toBe(true)
    page.type('three')
    expect(await page.file.pin()).toBe(true)
    expect(await versionsOf('lab.scm')).toEqual(expect.arrayContaining(['two', 'three']))
  })

  test('that says it cannot be stored is stored later', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    const [page, other] = [await Page.open('lab.scm'), await Page.open('lab.scm')]
    const saving = vi.spyOn(server.stores.documentStore, 'save')
      .mockRejectedValue(new Error('away'))
    page.type('two')
    expect(await page.file.settled()).toBe(false)
    expect(page.said[0]).toBe('The server cannot store it at the moment.')
    expect(page.file.state).toBe('saving')
    await sleep(200)
    expect(other.said).toEqual([])

    saving.mockRestore()
    await allSaved('two', page)
  })
})

describe('while there is no connection', () => {
  test('edits are kept, and stored afterwards', async () => {
    const page = await Page.open('lab.scm')
    await server.stop()
    await vi.waitFor(() => { expect(page.isConnected).toBe(false) })
    expect(page.file.state).toBe('saved')
    expect(await page.file.settled()).toBe(true)

    page.type('two')
    expect(page.file.state).toBe('kept')
    expect(await page.file.settled()).toBe(false)
    expect(await server.files()).toEqual({ 'lab.scm': 'one' })

    await server.start()
    page.live.reconnect()
    await allSaved('two', page)
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  test('that is not noticed yet, saving does not take forever', async () => {
    const page = await Page.open('lab.scm')
    page.type('two')
    vi.spyOn(page.socket, 'send').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout'] })
    page.type('three')
    const saved = page.file.settled()
    await vi.advanceTimersByTimeAsync(5000)
    expect(await saved).toBe(false)
  })

  test('any more, saving does not wait for an answer', async () => {
    const page = await Page.open('lab.scm')
    vi.spyOn(page.socket, 'send').mockReturnValue()
    page.type('two')
    const saved = page.file.settled()
    await page.disconnect()
    expect(await Promise.race([saved, sleep(1000)])).toBe(false)
  })

  test('two pages merge what each of them typed', async () => {
    await server.put('lab.scm', '1\n2\n')
    const [here, there] = [await Page.open('lab.scm'), await Page.open('lab.scm')]
    await here.disconnect()
    here.type('1 here\n2\n')
    there.type('1\n2 there\n')
    await allSaved('1\n2 there\n', there)
    here.connect()
    await allSaved('1 here\n2 there\n', here, there)
  })

  test('no other file replaces the one with edits', async () => {
    await server.put('other.scm', 'other')
    const page = await Page.open('lab.scm')
    await page.disconnect()
    page.type('two')
    await expect(page.open('other.scm')).rejects.toThrow('could not be saved')
    expect([page.file.name, page.text]).toEqual(['lab.scm', 'two'])
  })
})

describe('what this page does itself', () => {
  test('deleting, replacing and renaming end nothing', async () => {
    // So that word from the server comes first.
    slowDown({ answers: 30 })
    const page = await Page.open('lab.scm')
    page.type('two')
    await page.session.renameFile('lab.scm', 'hw.scm')
    expect(page.file.name).toBe('hw.scm')
    page.type('three')
    await allSaved('three', page)

    await page.session.replaceFile('hw.scm', (fs) => fs.saveFile('hw.scm', 'uploaded'))
    expect(page.session.getOpenFile()).toBeNull()
    await page.open('hw.scm')
    expect(page.text).toBe('uploaded')

    await page.session.deleteFile('hw.scm')
    expect(page.session.getOpenFile()).toBeNull()
    await sleep(50)
    expect(page.said).toEqual([])
    expect(await server.files()).toEqual({})
  })
})

describe('what happens to a file somewhere else', () => {
  test('a new name is followed', async () => {
    const page = await Page.open('lab.scm')
    await server.stores.documents.rename({ projectId: SCRATCH, name: 'lab.scm' }, 'hw.scm')
    await vi.waitFor(() => { expect(page.file.name).toBe('hw.scm') })
    page.type('two')
    await allSaved('two', page)
    expect(await server.files()).toEqual({ 'hw.scm': 'two' })
  })

  test('a new name is learned on coming back, before another file is taken for it', async () => {
    const page = await cameBack('two', async () => {
      await server.stores.documents.rename({ projectId: SCRATCH, name: 'lab.scm' }, 'hw.scm')
      await server.put('lab.scm', 'another')
    })
    await allSaved('two', page)
    expect(page.file.name).toBe('hw.scm')
    expect(await server.files()).toEqual({ 'lab.scm': 'another', 'hw.scm': 'two' })
  })

  test('a new name is learned while it opens', async () => {
    const real = fetch
    vi.stubGlobal('fetch', async (...args: Parameters<typeof fetch>) => {
      const response = await real(...args)
      await server.stores.documents.rename({ projectId: SCRATCH, name: 'lab.scm' }, 'hw.scm')
      return response
    })
    expect((await Page.open('lab.scm')).file.name).toBe('hw.scm')
  })

  const remove = (name: string) =>
    server.stores.documents.remove({ projectId: SCRATCH, name }, new Date())

  test('it is deleted', async () => {
    const page = await Page.open('lab.scm')
    await remove('lab.scm')
    await vi.waitFor(() => { expect(page.said).toEqual(['lab.scm is deleted']) })
    expect(page.file.state).toBe('saved')

    // It is back with the next edit.
    page.type('two')
    await allSaved('two', page)
    await page.file.refresh()
    await vi.waitFor(() => { expect(page.said).toEqual(['lab.scm is deleted', NOT_LIVE]) })
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  test('it is deleted under edits that are not stored: they are saved as it', async () => {
    const page = await Page.open('lab.scm')
    await page.disconnect()
    page.type('two')
    await remove('lab.scm')
    page.connect()
    await vi.waitFor(() => { expect(page.said).toEqual([NOT_LIVE]) })
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
    await page.open('lab.scm')
    expect(page.text).toBe('two')
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
    page.type('three')
    await allSaved('three', page)
  })

  test('it is deleted under an edit on its way: that is saved as it', async () => {
    const page = await Page.open('lab.scm')
    vi.spyOn(page.socket, 'send').mockReturnValue()
    page.type('two')
    await remove('lab.scm')
    await vi.waitFor(() => { expect(page.said).toEqual([NOT_LIVE]) })
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  // The latter as when a dump of the database is restored.
  test.each([
    ['another', 'other'],
    ['an earlier version', 'one'],
  ])('it is replaced by %s under edits: both are kept', async (_, other) => {
    const page = await Page.open('lab.scm')
    page.type('one and a half')
    await allSaved('one and a half', page)
    await page.disconnect()
    page.type('two')
    await remove('lab.scm')
    await server.put('lab.scm', other)
    page.connect()
    await vi.waitFor(() => {
      expect(page.said).toEqual([`lab.scm is now ${COPY}`, `${COPY} is not live any more`])
    })
    expect(await server.files()).toEqual({ 'lab.scm': other, [COPY]: 'two' })
    await page.open(page.file.name)
    page.type('three')
    await allSaved('three', page)
    expect(await server.files()).toEqual({ 'lab.scm': other, [COPY]: 'three' })
  })
})

/** A page that typed `edit` while it was away, during which `change` was made. */
async function cameBack(edit: string, change: () => Promise<unknown>): Promise<Page> {
  const page = await Page.open('lab.scm')
  await page.disconnect()
  page.type(edit)
  await change()
  page.connect()
  return page
}

describe('a file that is not live any more', () => {
  const switchOff = () => server.switchOff()
  const isStored = (contents: string) => vi.waitFor(async () => {
    expect(await server.files()).toEqual({ 'lab.scm': contents })
  }, { timeout: 5000 })

  test('has everything that was typed while it was being saved', async () => {
    slowDown({ saves: 30 })
    const page = await cameBack('two', switchOff)
    await vi.waitFor(() => { expect(page.file.state).toBe('saving') })
    page.type('two, three')
    const [settled, pinned] = [page.file.settled(), page.file.pin()]
    page.type('two, three, four')
    expect(await Promise.all([settled, pinned])).toEqual([true, true])
    await allSaved('two, three, four', page)
    expect(await server.files()).toEqual({ 'lab.scm': 'two, three, four' })
  })

  test('is saved again and again until that works', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    const page = await cameBack('two', async () => {
      await server.switchOff()
      vi.spyOn(server.stores.files, 'write')
        .mockRejectedValueOnce(new Error('away')).mockRejectedValueOnce(new Error('away'))
    })
    await allSaved('two', page)
    expect(page.said).toHaveLength(2)
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  test('is not saved to the account of whoever signs in next', async () => {
    const page = await cameBack('two', switchOff)
    page.isSignedOut = true
    await vi.waitFor(() => { expect(page.isConnected).toBe(false) })
    await sleep(200)
    expect(await page.file.settled()).toBe(false)
    expect(page.file.state).toBe('kept')
    expect(await server.files()).toEqual({ 'lab.scm': 'one' })
  })

  // An open file has the line breaks of its text changed.
  test('is no other file for having had Windows line breaks', async () => {
    await server.put('lab.scm', 'a\r\nb')
    const page = await cameBack('a\nb\nc', switchOff)
    await allSaved('a\nb\nc', page)
    expect(await server.files()).toEqual({ 'lab.scm': 'a\nb\nc' })
  })

  test('nor is it if nothing was typed until then', async () => {
    await server.put('lab.scm', 'a\r\nb')
    const page = await Page.open('lab.scm')
    await switchOff()
    await vi.waitFor(() => { expect(page.isWhole).toBe(true) }, { timeout: 5000 })
    page.type('a\nb\nc')
    await allSaved('a\nb\nc', page)
    expect(await server.files()).toEqual({ 'lab.scm': 'a\nb\nc' })
  }, 15_000)

  // The connection can break after an edit is stored, and before the page hears of it.
  test.each([
    ['here', (page: Page) => { page.type('one two') }],
    ['elsewhere', () => server.put('lab.scm', 'one two')],
    ['here while it was away', async (page: Page) => {
      await page.disconnect()
      page.type('one two')
      page.connect()
    }],
    ['here, and before that', async (page: Page, hear: () => void) => {
      page.type('one')
      page.type('two')
      await isStored('two')
      page.type('one two')
      hear()
    }],
  ])('is no other file for having in it what was typed %s last', async (_, change) => {
    const page = await Page.open('lab.scm')
    const file = page.file as unknown as { receive: (message: unknown) => void }
    const receive = file.receive.bind(file)
    const unheard: unknown[] = []
    file.receive = (message) => { unheard.push(message) }
    await change(page, () => { unheard.forEach(receive) })
    await isStored('one two')
    await vi.waitFor(() => { expect(page.text).toBe('one two') })
    await page.disconnect()
    page.type('one two three')
    await switchOff()
    page.connect()
    await allSaved('one two three', page)
    expect(await server.files()).toEqual({ 'lab.scm': 'one two three' })
  }, 15_000)

  test('shows what is saved elsewhere once it is looked at again', async () => {
    const page = await cameBack('two', switchOff)
    await allSaved('two', page)
    await server.put('lab.scm', 'three')
    await page.file.refresh()
    await allSaved('three', page)
  })

  test('can be deleted and renamed here', async () => {
    slowDown({ saves: 50 })
    const page = await cameBack('two', switchOff)
    await vi.waitFor(() => { expect(page.file.state).toBe('saving') })
    page.type('three')
    await page.session.renameFile('lab.scm', 'hw.scm')
    expect(page.file.name).toBe('hw.scm')
    page.type('four')
    const saving = page.file.settled()
    await page.session.deleteFile('hw.scm')
    await saving
    await sleep(200)
    expect(await server.files()).toEqual({})
  })
})

describe('edits that are not stored', () => {
  const kept = () => new UnsavedEdits(USER, 'z').earlier().map(({ contents }) => contents)

  test('are in the browser until they are', async () => {
    const page = await Page.open('lab.scm')
    await page.disconnect()
    page.type('two')
    await vi.waitFor(() => { expect(kept()).toEqual(['two']) }, { timeout: 3000 })
    page.type('three')
    // As when the page closes.
    expect(await page.file.settled()).toBe(false)
    expect(kept()).toEqual(['three'])
    page.connect()
    await allSaved('three', page)
    expect(kept()).toEqual([])
  })

  test('are there while one types without a pause', async () => {
    const page = await Page.open('lab.scm')
    await page.disconnect()
    for (let i = 0; i < 15; i++) {
      page.type(`${page.text}.`)
      await sleep(100)
    }
    expect(kept()).toHaveLength(1)
  })

  test('are not kept once they are undone', async () => {
    const page = await Page.open('lab.scm')
    await page.disconnect()
    page.type('two')
    await page.file.settled()
    page.type('one')
    await page.file.settled()
    expect(kept()).toEqual([])
  })

  test('are kept as a text alone once the file is not live any more', async () => {
    const page = await cameBack('two', () => {
      pages[0].isSignedOut = true
      return server.switchOff()
    })
    await vi.waitFor(() => { expect(page.isWhole).toBe(true) }, { timeout: 5000 })
    page.close()
    const [{ contents, live }] = new Page().unsaved.earlier()
    expect([contents, live]).toEqual(['two', undefined])
  })

  test('are kept together with what others type meanwhile', async () => {
    await server.put('lab.scm', '1\n2\n')
    vi.spyOn(console, 'error').mockReturnValue()
    const [here, there] = [await Page.open('lab.scm'), await Page.open('lab.scm')]
    vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    here.type('1 here\n2\n')
    await vi.waitFor(() => { expect(kept()).toEqual(['1 here\n2\n']) }, { timeout: 3000 })
    there.type('1 here\n2 there\n')
    await vi.waitFor(() => {
      expect(kept()).toEqual(['1 here\n2 there\n', '1 here\n2 there\n'])
    }, { timeout: 3000 })
  })

  test('are forgotten with the file', async () => {
    const page = await Page.open('lab.scm')
    await page.disconnect()
    page.type('two')
    await page.file.settled()
    page.session.discardOpenFile()
    expect(kept()).toEqual([])
  })

  test('stay when a file that has none is closed', async () => {
    const page = await Page.open('lab.scm')
    await page.disconnect()
    page.type('two')
    await page.file.settled()
    const options = { unsavedEdits: page.unsaved }
    page.connect()
    vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    vi.spyOn(console, 'error').mockReturnValue()
    await server.put('other.scm', 'other')
    const other = await page.live.open('other.scm', new Turns(), options)
    if (typeof other !== 'string') other.close()
    expect(kept()).toEqual(['two'])
  })
})

describe('edits of a page that was closed before they were stored', () => {
  /** Closes a page that typed `edit` while it was away, and opens another. */
  async function comeBack(edit: string, meanwhile?: () => Promise<unknown>): Promise<Page> {
    const page = await Page.open('lab.scm')
    await page.disconnect()
    page.type(edit)
    page.close()
    await meanwhile?.()
    return new Page()
  }

  const saved = (filename: string, copy: string | null = null) => [{ filename, copy }]

  test('are saved when the next one opens, with a version', async () => {
    const page = await comeBack('two')
    expect(await page.bringBack()).toEqual(saved('lab.scm'))
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
    expect(await versionsOf('lab.scm')).toContain('two')
    expect(await page.bringBack()).toEqual([])
  })

  test.each([
    ['changed', 'one, by another'],
    ['emptied', ''],
  ])('go to a copy if someone %s the file since', async (_, others) => {
    const page = await comeBack('two', () => server.put('lab.scm', others))
    expect(await page.bringBack()).toEqual(saved('lab.scm', COPY))
    expect(await server.files()).toEqual({ 'lab.scm': others, [COPY]: 'two' })
  })

  test('are saved if they undo what the server stored after that', async () => {
    const left = await Page.open('lab.scm')
    left.type('one two')
    await left.disconnect()
    left.type('one')
    left.close()
    await vi.waitFor(async () => {
      expect(await server.files()).toEqual({ 'lab.scm': 'one two' })
    }, { timeout: 5000 })
    expect(await new Page().bringBack()).toEqual(saved('lab.scm'))
    expect(await server.files()).toEqual({ 'lab.scm': 'one' })
  })

  test('go to a copy even if the text is that of an older version', async () => {
    await server.stores.history.record(SCRATCH, 'lab.scm', 'older', new Date(), true)
    const page = await comeBack('older', () => server.put('lab.scm', 'one, by another'))
    expect(await page.bringBack()).toEqual(saved('lab.scm', COPY))
  })

  /** A page that typed `edit`, and was closed before it heard that it is stored. */
  async function leftUnheard(edit: string) {
    const page = await Page.open('lab.scm')
    vi.spyOn(page.unsaved, 'drop').mockReturnValue()
    page.type(edit)
    expect(await page.file.pin()).toBe(true)
    page.close()
    expect(new Page().unsaved.earlier()).toHaveLength(1)
  }

  test('are saved once if they had arrived', async () => {
    await leftUnheard('two')
    await server.put('lab.scm', 'two, three')
    const page = new Page()
    expect(await page.bringBack()).toEqual([null])
    expect(await server.files()).toEqual({ 'lab.scm': 'two, three' })
    // Nor does the file stay open for that.
    expect(page.socket.configuration.providerMap.size).toBe(0)
  })

  test('are saved once if they had arrived in a file that is gone', async () => {
    await leftUnheard('two')
    await server.stores.documents.remove({ projectId: SCRATCH, name: 'lab.scm' }, new Date())
    await server.put('lab.scm', 'other')
    expect(await new Page().bringBack()).toEqual([null])
    expect(await server.files()).toEqual({ 'lab.scm': 'other' })
  })

  test('are saved once, with those of others that the server had not stored', async () => {
    await server.put('lab.scm', '1\n2\n')
    const [here, there] = [await Page.open('lab.scm'), await Page.open('lab.scm')]
    here.type('1 here\n2\n')
    await vi.waitFor(() => { expect(there.text).toBe('1 here\n2\n') })
    there.type('1 here\n2 there\n')
    await vi.waitFor(() => { expect(here.text).toBe('1 here\n2 there\n') })
    await server.kill()
    here.close()
    await there.disconnect()
    expect(await server.files()).toEqual({ 'lab.scm': '1\n2\n' })
    await server.start()

    expect(await new Page().bringBack()).toEqual(saved('lab.scm'))
    there.connect()
    await allSaved('1 here\n2 there\n', there)
    expect(await server.files()).toEqual({ 'lab.scm': '1 here\n2 there\n' })
  })

  test('are saved while the file is open', async () => {
    const page = await comeBack('two')
    await page.open('lab.scm')
    expect(await page.bringBack()).toEqual(saved('lab.scm'))
    await allSaved('two', page)
  })

  test('follow the file to its new name', async () => {
    const page = await comeBack('two', () =>
      server.stores.documents.rename({ projectId: SCRATCH, name: 'lab.scm' }, 'hw.scm'))
    expect(await page.bringBack()).toEqual(saved('hw.scm'))
    expect(await server.files()).toEqual({ 'hw.scm': 'two' })
  })

  test('go to a copy of the file by its new name', async () => {
    const page = await comeBack('two', async () => {
      await server.stores.documents.rename({ projectId: SCRATCH, name: 'lab.scm' }, 'hw.scm')
      await server.put('hw.scm', 'three')
      await server.put('lab.scm', 'one')
    })
    const copy = 'hw (from this browser).scm'
    expect(await page.bringBack()).toEqual(saved('hw.scm', copy))
    expect(await server.files()).toEqual({ 'hw.scm': 'three', 'lab.scm': 'one', [copy]: 'two' })
  })

  test.each([
    ['deleted', async () => {
      await server.stores.documents.remove({ projectId: SCRATCH, name: 'lab.scm' }, new Date())
    }],
    ['no longer edited live', () => server.switchOff()],
  ])('are saved as the file if it is %s', async (_, change) => {
    const page = await comeBack('two', change)
    expect(await page.bringBack()).toEqual(saved('lab.scm'))
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  test('stay in the browser while the server cannot store them', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    const page = await comeBack('two')
    vi.spyOn(server.stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    await expect(page.bringBack()).rejects.toThrow('cannot store them')
    expect(page.unsaved.earlier()).toHaveLength(1)
  })

  test('stay there too if the server has them, but cannot store them', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    const saving = vi.spyOn(server.stores.documentStore, 'save')
      .mockRejectedValue(new Error('away'))
    const left = await Page.open('lab.scm')
    left.type('two')
    expect(await left.file.settled()).toBe(false)
    left.close()
    const page = await Page.open('lab.scm')
    expect(page.text).toBe('two')
    await expect(page.bringBack()).rejects.toThrow('cannot store them')
    expect(page.unsaved.earlier()).toHaveLength(1)
    saving.mockRestore()
    expect(await page.bringBack()).toEqual([null])
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })
})

describe('the people who have a file open', () => {
  const LAB: OpenProject = {
    id: 'lab', name: 'Lab', owner: USER, role: 'owner', others: [], isScratch: false,
  }
  const lab = { projectId: LAB.id, name: 'lab.scm' }

  /** Does something with the session of someone else, on a computer of their own. */
  async function as<T>(id: string, action: () => Promise<T>): Promise<T> {
    server.user = { id, name: `${id} Lovelace` }
    const result = await action()
    server.user = { id: USER, name: USER }
    return result
  }

  const openLab = () => Page.open('lab.scm', LAB)
  const openAs = (id: string) => as(id, openLab)

  async function reconnect(page: Page) {
    page.connect()
    await vi.waitFor(() => { expect(page.isConnected).toBe(true) }, { timeout: 5000 })
  }

  const others = ({ file }: Page) => file.others.map(({ name }) => name)

  const see = (page: Page, ...names: string[]) =>
    vi.waitFor(() => { expect(others(page)).toEqual(names) }, { timeout: 2000 })

  beforeEach(async () => {
    const { projects, documents, shares } = server.stores
    await projects.create({ id: LAB.id, ownerId: USER, name: LAB.name })
    await documents.write(lab, new TextEncoder().encode('one'))
    await shares.addLink(LAB.id, 'view')
    const { links } = await shares.sharingOf(LAB.id)
    for (const id of ['Ada', 'Grace']) await shares.follow(id, links.view ?? '')
    setAccount(USER)
  })

  afterEach(() => { setAccount(null) })

  test('are named once each, without oneself, from when they come until they leave', async () => {
    const [here] = [await openLab(), await openLab()]
    expect(others(here)).toEqual([])
    const [grace, ada] = [await openAs('Grace'), await openAs('Ada')]
    const again = await openAs('Ada')
    await see(here, 'Ada Lovelace', 'Grace Lovelace')
    ada.close()
    grace.close()
    await see(here, 'Ada Lovelace')
    again.close()
    await see(here)
  })

  test('are there again as soon as the connection is', async () => {
    const [here, ada] = [await openLab(), await openAs('Ada')]
    await see(here, 'Ada Lovelace')
    await ada.disconnect()
    await see(here)
    await as('Ada', () => reconnect(ada))
    await see(here, 'Ada Lovelace')
    await here.disconnect()
    await see(here)
    await reconnect(here)
    await see(here, 'Ada Lovelace')
  })

  test('stay while their page is hidden, where a browser lets it say little', async () => {
    const all = vi.spyOn(Awareness.prototype, 'setLocalState')
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    const [here, ada] = [await openLab(), await openAs('Ada')]
    await see(here, 'Ada Lovelace')
    const seen: string[][] = []
    here.file.awareness?.on('change', () => seen.push(others(here)))

    // As if nobody, the server included, had heard of anyone for an hour.
    const known = all.mock.contexts as Awareness[]
    expect(new Set(known).size).toBeGreaterThanOrEqual(3)
    for (const { meta } of known) for (const each of meta.values()) each.lastUpdated -= 3_600_000
    // In steps, so that each page still answers when the server asks whether it is there.
    const asked = vi.spyOn(AnySocket.prototype, 'ping')
    const emitted = vi.spyOn(AnySocket.prototype, 'emit')
    const answers = () => emitted.mock.calls.filter(([event]) => event === 'pong').length
    for (let step = 0; step < 20; step++) {
      vi.advanceTimersByTime(200)
      do {
        await new Promise((resolve) => setTimeout(resolve, 5))
      } while (answers() < asked.mock.calls.length)
    }
    expect(asked).toHaveBeenCalled()
    ada.file.awareness?.setLocalStateField('edits', 1)
    await vi.waitFor(() => { expect(seen).not.toEqual([]) })
    expect(new Set(seen.flat())).toEqual(new Set(['Ada Lovelace']))
    expect(seen).not.toContainEqual([])
  })

  test('say that they are there now and then, which keeps their connection', async () => {
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    const { file } = await openLab()
    const said = vi.fn()
    file.awareness?.on('update', said)
    vi.advanceTimersByTime(60_000)
    expect(said).toHaveBeenCalledTimes(4)
  })

  // The client takes them out itself when a page is left, which the browser may keep.
  test('are there again when they come back to a page that they had left', async () => {
    const [here, ada] = [await openLab(), await openAs('Ada')]
    await see(here, 'Ada Lovelace')
    window.dispatchEvent(new Event('pagehide'))
    await ada.disconnect()
    await see(here)
    await as('Ada', () => reconnect(ada))
    await see(here, 'Ada Lovelace')
  })

  test('are not said to be there once the file is not live any more', async () => {
    const [here] = [await openLab(), await openAs('Ada')]
    await see(here, 'Ada Lovelace')
    const { awareness } = here.file
    await server.stores.documents.remove(lab, new Date())
    await vi.waitFor(() => { expect(here.isWhole).toBe(true) })
    expect(others(here)).toEqual([])
    expect(awareness?.getStates().size).toBe(0)
  })
})

describe('a file that cannot be edited live', () => {
  test('is saved as a whole where the server has that switched off', async () => {
    await server.switchOff()
    const page = await Page.open('lab.scm')
    page.type('two')
    expect(await page.file.settled()).toBe(true)
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
    expect(page.socket).toBeNull()
  })

  // One that does not know the question.
  test('is saved as a whole where the server is an older one', async () => {
    const real = fetch
    vi.stubGlobal('fetch', (url: string, init?: RequestInit) => url.endsWith('/documents')
      ? Promise.resolve(new Response('', { status: 404 })) : real(url, init))
    const page = await Page.open('lab.scm')
    page.type('two')
    expect(await page.file.settled()).toBe(true)
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  test('is saved as a whole once that is switched off, without a copy', async () => {
    const page = await Page.open('lab.scm')
    page.type('two')
    await allSaved('two', page)
    await page.disconnect()
    page.type('three')
    await server.switchOff()
    page.connect()
    await allSaved('three', page)
    page.type('four')
    expect(await page.file.settled()).toBe(true)
    expect(await server.files()).toEqual({ 'lab.scm': 'four' })
    // Whoever types in it need not know.
    expect(page.said).toEqual([])
  })

  test('is saved as a whole where no socket gets through', async () => {
    let isBlocked = true
    vi.stubGlobal('WebSocket', class extends WebSocket {
      constructor(url: string) {
        super(isBlocked ? 'ws://127.0.0.1:1' : url)
      }
    })
    const page = await Page.open('lab.scm')
    page.type('two')
    expect(await page.file.settled()).toBe(true)
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })

    const start = Date.now()
    await page.open('lab.scm')
    expect(Date.now() - start).toBeLessThan(1000)

    // And live again once one does.
    isBlocked = false
    await vi.waitFor(() => { expect(page.socket.status).toBe('connected') },
      { timeout: 10_000 })
    await page.open('lab.scm')
    expect(page.isConnected).toBe(true)

    // From then on, it waits for a lost connection again.
    page.socket.webSocket?.close()
    await vi.waitFor(() => { expect(page.isConnected).toBe(false) })
    await page.open('lab.scm')
    expect(page.isConnected).toBe(true)
  }, 15_000)

  test('is saved as a whole once sockets do not get through any more', async () => {
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    const page = await Page.open('lab.scm')
    await page.disconnect()
    page.type('two')
    await vi.advanceTimersByTimeAsync(10_000)
    expect(page.file.state).toBe('kept')
    await vi.advanceTimersByTimeAsync(5000)
    await allSaved('two', page)
    expect(page.said).toEqual([])
    expect(await server.files()).toEqual({ 'lab.scm': 'two' })
  })

  test('is not one for the server being away, however long', async () => {
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    const [page, other] = [await Page.open('lab.scm'), await Page.open('lab.scm')]
    vi.spyOn(Connectivity, 'checkNow').mockResolvedValue('offline')
    await server.stop()
    page.type('zero one')
    other.type('one two')
    await vi.advanceTimersByTimeAsync(60_000)
    vi.useRealTimers()
    await server.start()
    await allSaved('zero one two', page, other)
    expect([page.isWhole, other.isWhole]).toEqual([false, false])
    expect(await server.files()).toEqual({ 'lab.scm': 'zero one two' })
  }, 15_000)

  test.each([
    ['not all text', new Uint8Array([0x61, 0xff])],
    ['too long', 'x'.repeat(MAX_LENGTH + 1)],
  ])('can be looked at if it is %s', async (_, contents) => {
    await server.put('lab.scm', contents)
    const page = await Page.open('lab.scm')
    expect(page.file.access).toBe('view')
  })

  test('that got too long here is saved, to look at', async () => {
    const page = await Page.open('lab.scm')
    const text = 'x'.repeat(MAX_LENGTH + 1)
    page.type(text)
    await vi.waitFor(() => { expect(page.said).toEqual([NOT_LIVE]) })
    await page.open('lab.scm')
    expect(page.file.access).toBe('view')
    expect(page.text).toBe(text)
    expect(await server.files()).toEqual({ 'lab.scm': text })
  })

  test('is not there', async () => {
    await expect(Page.open('none.scm')).rejects.toThrow('404')
  })

  test('is not opened while the server cannot load it', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    vi.spyOn(server.stores.documentStore, 'read').mockRejectedValueOnce(new Error('away'))
    await expect(Page.open('lab.scm')).rejects.toThrow('cannot open it at the moment')
    await Page.open('lab.scm')
  })

  test('for now is loaded again, by a page that has it open', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    const page = await Page.open('lab.scm')
    await server.stop()
    page.type('two')
    vi.spyOn(server.stores.documentStore, 'projectOf').mockRejectedValueOnce(new Error('away'))
    await server.start()
    await allSaved('two', page)
    expect(page.said).toEqual([])
  }, 15_000)
})

test('no file is opened once the session has ended', async () => {
  vi.stubGlobal('fetch', () => Promise.resolve(new Response('', { status: 401 })))
  await expect(Page.open('lab.scm')).rejects.toThrow(NotSignedInError)
})

test('a page whose session has ended says so once, and keeps its edits', async () => {
  const page = await Page.open('lab.scm')
  server.user = 'signedOut'
  await vi.waitFor(() => { expect(page.said).toEqual(['signed out']) })
  page.isSignedOut = true
  page.type('two')
  page.live.reconnect()
  await sleep(300)
  expect(page.said).toEqual(['signed out'])
  expect(page.file.state).toBe('kept')
})
