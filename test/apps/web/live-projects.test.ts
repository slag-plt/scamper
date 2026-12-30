import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { FileSession } from '../../../src/app/web/file-session'
import { LiveFiles } from '../../../src/app/web/live-files'
import {
  bringBackToProject,
  UnsavedEdits,
  type Edits,
} from '../../../src/app/web/unsaved-edits'
import type { Backend } from '../../../src/fs'
import { fingerprint } from '../../../src/fs/fs'
import type { Access } from '../../../src/fs/projects'
import { ServerProjects } from '../../../src/fs/server-projects'
import { editTo } from '../../../src/live/text'
import { required } from '../../dom'
import { SCRATCH, USER } from '../../stubs/file-server'
import { LiveServer, noteCutOff } from '../../stubs/live-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

// Files that are edited live in projects (#903): what a page hears of the files beside
// the open one, and what becomes of that and its edits once it is in another project.
// What a page does with a single project is live-files.test.ts's business.

let server: LiveServer
let projects: ServerProjects
let pages: Page[]

/** A page of the IDE that shows one project, without the IDE. */
class Page {
  /** How often it was told that the project has other files. */
  timesChanged = 0
  /** Where its file is, for each time that it was told of another project. */
  readonly moves: (string | null)[] = []
  readonly live: LiveFiles
  readonly session: FileSession
  readonly unsaved = new UnsavedEdits(USER, `visit ${pages.length}`)

  constructor(readonly backend: Backend) {
    this.live = new LiveFiles(server.url, backend, () => undefined)
    this.session = new FileSession(backend, {
      liveFiles: this.live,
      onSaveError: () => undefined,
      onEnded: ({ movedTo }) => { this.moves.push(movedTo) },
      onProjectChanged: () => { this.timesChanged++ },
      unsavedEdits: this.unsaved,
    })
    pages.push(this)
  }

  static async of(project: string, filename?: string): Promise<Page> {
    const page = new Page(required(await projects.open(project), 'the project'))
    if (filename !== undefined) await page.session.switchTo(filename, () => undefined)
    return page
  }

  get file() {
    return required(this.session.getOpenFile(), 'an open file')
  }

  type(contents: string) {
    editTo(this.file.text, contents)
  }

  private get isConnected(): boolean {
    return Reflect.get(this.file, 'isConnected') as boolean
  }

  async disconnect() {
    (Reflect.get(this.live, 'socket') as { disconnect: () => void }).disconnect()
    await vi.waitFor(() => { expect(this.isConnected).toBe(false) })
  }

  connect() {
    this.live.reconnect()
    const socket = Reflect.get(this.live, 'socket') as { connect: () => Promise<unknown> }
    void socket.connect()
  }

  close() {
    this.session.getOpenFile()?.close()
    this.live.close()
  }

  /** Saves the edits of earlier visits, and @returns the names of the projects too. */
  async bringBack() {
    const outcomes: unknown[] = []
    await this.unsaved.forEachEarlier(async (edits) => {
      const saved = await bringBackToProject(
        { backend: this.backend, liveFiles: this.live }, projects, edits)
      outcomes.push(saved && { ...saved, project: saved.project?.name })
      this.unsaved.drop(edits.key)
    })
    return outcomes
  }
}

const saved = (filename: string, rest: object = {}) =>
  [{ filename, copy: null, project: undefined, isRescued: false, ...rest }]

/** @returns what is stored in the project `id`, by name */
async function filesIn(id: string): Promise<Record<string, string>> {
  const { files } = server.stores
  const entries = (await files.list(id)).map(async ({ name }) =>
    [name, new TextDecoder().decode(await files.read(id, name))] as const)
  return Object.fromEntries(await Promise.all(entries))
}

/** Moves lab.scm out of Scratch into a new project, as sharing it does. */
const moveOut = () =>
  projects.create('lab', { project: SCRATCH, folder: '', names: [], move: 'lab.scm' })

const keep = (edits: Omit<Edits, 'seen'>, visit = 'earlier') => {
  new UnsavedEdits(USER, visit).keep({ ...edits, seen: [fingerprint('one')] })
}

beforeEach(async () => {
  pages = []
  installMemoryStorage()
  server = await LiveServer.start()
  projects = new ServerProjects(server.url)
  await server.put('lab.scm', 'one')
})

afterEach(async () => {
  for (const page of pages) page.close()
  vi.restoreAllMocks()
  await server.stop()
  vi.unstubAllGlobals()
  uninstallMemoryStorage()
})

describe('a page with an open file hears', () => {
  test('that its project has other files, and nothing of other projects', async () => {
    const other = await projects.create('other')
    const [here, there] = [await Page.of(SCRATCH, 'lab.scm'), await Page.of(other)]
    await there.backend.fs.saveFile('theirs.scm', '')
    await there.session.switchTo('theirs.scm', () => undefined)
    const before = there.timesChanged

    await server.put('new.scm', '')
    await vi.waitFor(() => { expect(here.timesChanged).toBe(1) })
    await here.backend.fs.renameFile('new.scm', 'newer.scm')
    await vi.waitFor(() => { expect(here.timesChanged).toBe(2) })
    await here.backend.fs.deleteFile('newer.scm')
    await vi.waitFor(() => { expect(here.timesChanged).toBe(3) })
    expect(there.timesChanged).toBe(before)
  })

  test('that there may be others once it has been away, and not at first', async () => {
    const page = await Page.of(SCRATCH, 'lab.scm')
    expect(page.timesChanged).toBe(0)
    await page.disconnect()
    page.connect()
    await vi.waitFor(() => { expect(page.timesChanged).toBe(1) })
  })
})

describe('a file that is moved to another project while it is open', () => {
  test('is let go of, with everything that was typed', async () => {
    const page = await Page.of(SCRATCH, 'lab.scm')
    page.type('one, two')
    await page.file.pin()
    const id = await moveOut()
    await vi.waitFor(() => { expect(page.moves).toEqual([id]) })
    expect([await filesIn(SCRATCH), await filesIn(id)]).toEqual([{}, { 'lab.scm': 'one, two' }])
    page.session.discardOpenFile()
    expect(await page.bringBack()).toEqual([])
  })

  test('gets what had not arrived, once the page lets go of it', async () => {
    const page = await Page.of(SCRATCH, 'lab.scm')
    await page.disconnect()
    page.type('one, two')
    const id = await moveOut()
    page.connect()
    await vi.waitFor(() => { expect(page.moves).toEqual([id]) })
    expect(page.file.state).toBe('kept')
    expect(await page.file.settled()).toBe(true)
    page.session.discardOpenFile()

    expect(await page.bringBack()).toEqual(saved('lab.scm', { project: 'lab' }))
    expect([await filesIn(SCRATCH), await filesIn(id)]).toEqual([{}, { 'lab.scm': 'one, two' }])
    expect(await page.bringBack()).toEqual([])
  })

  test('says so again whenever the page looks, until it is let go of', async () => {
    const page = await Page.of(SCRATCH, 'lab.scm')
    const id = await moveOut()
    await vi.waitFor(() => { expect(page.moves).toEqual([id]) })
    await page.file.refresh()
    expect(page.moves).toEqual([id, id])
  })

  test('leaves what it had not sent only once', async () => {
    const page = await Page.of(SCRATCH, 'lab.scm')
    await page.disconnect()
    page.type('one, two')
    await moveOut()
    page.connect()
    await vi.waitFor(() => { expect(page.moves).toHaveLength(1) })
    expect(await Promise.all([page.file.settled(), page.file.pin()])).toEqual([true, true])
    page.session.discardOpenFile()
    expect(new UnsavedEdits(USER, 'later').earlier()).toHaveLength(1)
  })

  test('knows if this browser has no room for what it had not sent', async () => {
    const page = await Page.of(SCRATCH, 'lab.scm')
    await page.disconnect()
    await moveOut()
    vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new Error('quota') })
    page.type('one, two')
    page.connect()
    await vi.waitFor(() => { expect(page.moves).toHaveLength(1) })
    expect(await page.file.settled()).toBe(false)
    vi.restoreAllMocks()
    expect(await page.file.settled()).toBe(true)
    expect(page.unsaved.earlier()).toMatchObject([{ contents: 'one, two' }])
  })

  test('is not saved in Scratch again by closing the page first', async () => {
    const page = await Page.of(SCRATCH, 'lab.scm')
    await page.disconnect()
    page.type('one, two')
    page.close()
    const id = await moveOut()

    // Which does not know of the move: the edits say Scratch.
    const later = await Page.of(SCRATCH)
    expect(await later.bringBack()).toEqual(saved('lab.scm', { project: 'lab' }))
    expect([await filesIn(SCRATCH), await filesIn(id)]).toEqual([{}, { 'lab.scm': 'one, two' }])
  })
})

describe('a file in a project of someone else', () => {
  const theirs = 'theirs'

  beforeEach(async () => {
    const { projects: all, files } = server.stores
    await all.create({ id: theirs, ownerId: 'grace', name: 'theirs' })
    await files.write(theirs, 'lab.scm', new TextEncoder().encode('one'))
  })

  /** Lets this user do that with it from now on. */
  async function allow(access: Access) {
    const { shares, sharingStore } = server.stores
    await sharingStore.remove(theirs)
    await sharingStore.addLink(theirs, access, access)
    await shares.follow(USER, access)
  }

  /** The owner replaces what is in it. */
  const replace = (contents: string) => server.stores.documents.write(
    { projectId: theirs, name: 'lab.scm' }, new TextEncoder().encode(contents))

  test('can be edited, or only looked at, as the server says', async () => {
    await allow('edit')
    expect((await Page.of(theirs, 'lab.scm')).file.access).toBe('edit')
    await allow('view')
    const page = await Page.of(theirs, 'lab.scm')
    expect(page.file.access).toBe('view')
    await replace('two')
    await vi.waitFor(() => { expect(page.file.text.toJSON()).toBe('two') })
    expect(page.file.state).toBe('saved')
  })

  test.each<[Access, Access]>([
    ['edit', 'view'],
    ['view', 'edit'],
  ])('ends if one may %s it, and %s it once the connection is back', async (before, after) => {
    await allow(before)
    const page = await Page.of(theirs, 'lab.scm')
    await page.disconnect()
    await allow(after)
    page.connect()
    // It is in no other project. What it is now is for the page to ask.
    await vi.waitFor(() => { expect(page.moves).toEqual([null]) })
    await page.session.switchTo('lab.scm', () => undefined)
    expect(page.file.access).toBe(after)
  })

  test('is not written if it can only be looked at, live or not', async () => {
    await allow('view')
    const cutOff = await Page.of(theirs)
    noteCutOff(cutOff.live)
    await cutOff.session.switchTo('lab.scm', () => undefined)
    const put = vi.spyOn(globalThis, 'fetch')
    for (const [each, access] of [
      [await Page.of(theirs, 'lab.scm'), 'view'],
      [cutOff, 'cut-off'],
    ] as const) {
      expect(each.file.access).toBe(access)
      // Which the editor does not let anyone do.
      each.type('mine')
      await each.file.settled()
    }
    expect(put.mock.calls.filter(([, init]) => init?.method === 'PUT')).toEqual([])
    expect(await filesIn(theirs)).toEqual({ 'lab.scm': 'one' })
  })
})

describe('edits from an earlier visit are saved', () => {
  test('in the project that they were made in, whichever is shown', async () => {
    const [a, b] = [await projects.create('a'), await projects.create('b')]
    for (const id of [a, b]) {
      await (await Page.of(id)).backend.fs.saveFile('lab.scm', 'one')
    }
    keep({ project: a, filename: 'lab.scm', contents: 'two' })
    expect(await (await Page.of(b)).bringBack())
      .toEqual(saved('lab.scm', { project: 'a' }))
    expect([await filesIn(a), await filesIn(b), await filesIn(SCRATCH)])
      .toEqual([{ 'lab.scm': 'two' }, { 'lab.scm': 'one' }, { 'lab.scm': 'one' }])
  })

  test('live, if that is how they were made', async () => {
    const id = await projects.create('a')
    const page = await Page.of(id)
    await page.backend.fs.saveFile('lab.scm', 'one')
    await page.session.switchTo('lab.scm', () => undefined)
    await page.disconnect()
    page.type('one, two')
    page.close()
    expect(new UnsavedEdits(USER).earlier()).toMatchObject([{ project: id, live: {} }])

    const other = await Page.of(id, 'lab.scm')
    expect(await (await Page.of(SCRATCH)).bringBack()).toEqual(saved('lab.scm', { project: 'a' }))
    await vi.waitFor(() => { expect(other.file.text.toJSON()).toBe('one, two') })
  })

  // Those of releases that knew no projects have none in them.
  test.each([['Scratch', true], ['another project', false]])(
    'in Scratch if they are from before there were projects, with %s shown',
    async (_, isScratch) => {
      const page = await Page.of(isScratch ? SCRATCH : await projects.create('other'))
      keep({ filename: 'lab.scm', contents: 'two' })
      expect(await page.bringBack())
        .toEqual(saved('lab.scm', { project: isScratch ? undefined : 'Scratch' }))
      expect(await filesIn(SCRATCH)).toEqual({ 'lab.scm': 'two' })
    },
  )

  test('in Scratch, beside its files, if their project is gone', async () => {
    const id = await projects.create('gone')
    await projects.remove(id)
    keep({ project: id, filename: 'lab.scm', contents: 'theirs' }, 'earlier 1')
    keep({ project: id, filename: 'hw.scm', contents: 'mine' }, 'earlier 2')
    const copy = 'lab (from this browser).scm'
    expect(await (await Page.of(SCRATCH)).bringBack()).toEqual([
      ...saved('lab.scm', { copy, isRescued: true }),
      ...saved('hw.scm', { isRescued: true }),
    ])
    expect(await filesIn(SCRATCH))
      .toEqual({ 'lab.scm': 'one', [copy]: 'theirs', 'hw.scm': 'mine' })
  })

  test('in Scratch if their project may only be looked at by now', async () => {
    const { stores } = server
    const theirs = 'theirs'
    await stores.projects.create({ id: theirs, ownerId: 'grace', name: 'theirs' })
    await stores.files.write(theirs, 'lab.scm', new TextEncoder().encode('one'))
    await stores.sharingStore.addLink(theirs, 'view', 'token')
    await stores.sharingStore.join(USER, 'token')
    keep({ project: theirs, filename: 'lab.scm', contents: 'two' })
    expect(await (await Page.of(SCRATCH)).bringBack())
      .toEqual(saved('lab.scm', { copy: 'lab (from this browser).scm', isRescued: true }))
    expect(await filesIn(theirs)).toEqual({ 'lab.scm': 'one' })
  })

  test.each([['live', true], ['as text', false]])(
    'in Scratch if the account with their project is full, %s', async (_, isLive) => {
      const { stores } = server
      const theirs = 'theirs'
      await stores.projects.create({ id: theirs, ownerId: 'grace', name: 'theirs' })
      await stores.files.write(theirs, 'hw.scm', new TextEncoder().encode('one'))
      await stores.sharingStore.addLink(theirs, 'edit', 'token')
      await stores.sharingStore.join(USER, 'token')
      if (isLive) {
        const page = await Page.of(theirs, 'hw.scm')
        await page.disconnect()
        page.type('one, two')
        page.close()
      } else {
        keep({ project: theirs, filename: 'hw.scm', contents: 'one, two' })
      }
      const usageOf = stores.projects.usageOf.bind(stores.projects)
      const usage = vi.spyOn(stores.projects, 'usageOf').mockImplementation((owner) =>
        owner === 'grace' ? Promise.resolve({ projects: 1, bytes: 1e12 }) : usageOf(owner))
      expect(await (await Page.of(SCRATCH)).bringBack())
        .toEqual(saved('hw.scm', { isRescued: true }))
      expect(await filesIn(SCRATCH)).toEqual({ 'lab.scm': 'one', 'hw.scm': 'one, two' })
      expect(await filesIn(theirs)).toEqual({ 'hw.scm': 'one' })

      // And nowhere if there is no room at all.
      keep({ project: theirs, filename: 'hw.scm', contents: 'three' }, 'later')
      usage.mockResolvedValue({ projects: 1, bytes: 1e12 })
      await expect((await Page.of(SCRATCH)).bringBack()).rejects.toThrow('there is no room')
      expect(new UnsavedEdits(USER).earlier()).toMatchObject([{ contents: 'three' }])
    })

  test('in Scratch even if a file there once had the same text', async () => {
    const page = await Page.of(SCRATCH)
    const before = new Date(Date.now() - 1_000_000)
    await page.backend.history.record('lab.scm', 'mine', before, { force: true })
    const id = await projects.create('gone')
    await projects.remove(id)
    keep({ project: id, filename: 'lab.scm', contents: 'mine' })
    const copy = 'lab (from this browser).scm'
    expect(await page.bringBack()).toEqual(saved('lab.scm', { copy, isRescued: true }))
    // Again, as after a crash before they were dropped, and there is still one copy.
    keep({ project: id, filename: 'lab.scm', contents: 'mine' })
    await page.bringBack()
    expect(await filesIn(SCRATCH)).toEqual({ 'lab.scm': 'one', [copy]: 'mine' })
  })

  test('not again if they had arrived, though someone else has typed since', async () => {
    const id = await projects.create('a')
    const page = await Page.of(id)
    await page.backend.fs.saveFile('lab.scm', 'one')
    await page.session.switchTo('lab.scm', () => undefined)
    await page.file.pin()
    const other = await Page.of(id, 'lab.scm')
    page.type('one, two')
    // Before it hears that they are stored.
    page.close()
    expect(new UnsavedEdits(USER).earlier()).toHaveLength(1)
    await vi.waitFor(async () => { expect(await filesIn(id)).toEqual({ 'lab.scm': 'one, two' }) })
    other.type('one, two, three')
    await other.file.settled()

    const close = vi.spyOn(LiveFiles.prototype, 'close')
    expect(await (await Page.of(SCRATCH)).bringBack()).toEqual([null])
    expect(await filesIn(id)).toEqual({ 'lab.scm': 'one, two, three' })
    // The connection to that project.
    expect(close).toHaveBeenCalledOnce()
  })

  test('at another time if the server is away', async () => {
    const id = await projects.create('a')
    const page = await Page.of(SCRATCH)
    keep({ project: id, filename: 'lab.scm', contents: 'two' })
    vi.stubGlobal('fetch', () => Promise.reject(new TypeError('Failed to fetch')))
    await expect(page.bringBack()).rejects.toThrow()
    expect(page.unsaved.earlier()).toHaveLength(1)
  })
})

test('edits that cannot be set aside stay where they were', () => {
  const unsaved = new UnsavedEdits(USER, '1')
  unsaved.keep({ filename: 'lab.scm', contents: 'mine', seen: [] })
  const setItem = localStorage.setItem.bind(localStorage)
  vi.spyOn(localStorage, 'setItem')
    .mockImplementationOnce(() => { throw new Error('quota') }).mockImplementation(setItem)
  unsaved.setAside()
  expect(new UnsavedEdits(USER, '2').earlier()).toMatchObject([{ contents: 'mine' }])
})
