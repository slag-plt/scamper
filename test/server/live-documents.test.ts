// @vitest-environment node

// Files edited over the live channel, by pages that each have a socket and the client
// that the IDE will have. Who may have a socket at all is live.test.ts's business, and
// what becomes of a file documents.test.ts's.

import { once } from 'node:events'
import { createServer, type Server } from 'node:http'
import type { AddressInfo } from 'node:net'
import { HocuspocusProvider } from '@hocuspocus/provider'
import { Document } from '@hocuspocus/server'
import * as encoding from 'lib0/encoding'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { WebSocket } from 'ws'
import { applyAwarenessUpdate, Awareness, encodeAwarenessUpdate } from 'y-protocols/awareness'
import * as Y from 'yjs'

import type { Access } from '../../src/fs/projects'
import { MERGE_WINDOW_MS } from '../../src/history/policy'
import type { Presence } from '../../src/live/person'
import { TEXT_NAME, textIn } from '../../src/live/text'
import { MAX_LENGTH, MAX_TO_LOAD, workOn } from '../../server/src/documents'
import { FairShare } from '../../server/src/fair-share'
import { MAX_ACCOUNT_BYTES } from '../../server/src/limits'
import {
  createLiveChannel,
  LIVE_PATH,
  LIVE_SERVER_OPTIONS,
  type LiveChannel,
} from '../../server/src/live'
import {
  createLiveDocuments,
  MAX_ALIKE,
  MAX_OPEN,
  MAX_PARTS_OPEN,
  type LiveDocuments,
} from '../../server/src/live-documents'
import { LiveTraffic } from '../../server/src/live-traffic'
import { memoryStores } from '../../server/src/store'
import { connectPage, toldStored, type LivePage } from './live-page'
import { farApart, madeEdit } from './made-edits'
import { ORIGIN } from './memory-auth'

const ADA = 'user-ada'
const GRACE = 'user-grace'
const RETRY_MS = 50

/** Ada's project, which has the files. */
const SCRATCH = await memoryStores().projects.scratchOf(ADA)

let stores: ReturnType<typeof memoryStores>
let server: Server
let documents: LiveDocuments
let live: LiveChannel
let port = 0
let pages: LivePage[]
let isSignedOut = false

/**
 * Starts a server with the files there are, at the same address as the last.
 * @param beatMs how often it checks the pages, or undefined for hardly ever
 */
async function start(beatMs?: number) {
  server = createServer(LIVE_SERVER_OPTIONS).listen(port, '127.0.0.1')
  documents = createLiveDocuments(stores, RETRY_MS)
  live = createLiveChannel(server, {
    isTrusted: ({ origin }) => Promise.resolve(origin === ORIGIN),
    userOf: ({ cookie = '' }) =>
      Promise.resolve(isSignedOut ? 'signedOut' : { id: cookie, name: `${cookie} Lovelace` }),
    documents,
    beatMs,
  })
  await once(server, 'listening')
  port = (server.address() as AddressInfo).port
}

/** Stops the server as a signal does. */
async function stop() {
  const stopped = once(server, 'close')
  server.close()
  await live.close()
  await stopped
}

beforeEach(async () => {
  pages = []
  port = 0
  isSignedOut = false
  stores = memoryStores()
  // As every request for a file does.
  await stores.projects.scratchOf(ADA)
  await start()
})

afterEach(async () => {
  for (const { provider } of pages) provider.destroy()
  vi.restoreAllMocks()
  vi.useRealTimers()
  await stop()
})

const file = (name: string) => ({ projectId: SCRATCH, name })

/** @returns the id of a second project of Ada's */
async function makeLab(): Promise<string> {
  await stores.projects.create({ id: 'lab', ownerId: ADA, name: 'Lab' })
  return 'lab'
}

const put = (name: string, contents: string) =>
  stores.documents.write(file(name), new TextEncoder().encode(contents))

/** @returns what the storage holds, whatever is open */
async function stored(name: string, projectId = SCRATCH): Promise<string | undefined> {
  const bytes = await stores.files.read(projectId, name)
  return bytes && new TextDecoder().decode(bytes)
}

async function idOf(name: string, projectId = SCRATCH): Promise<string> {
  const opened = await stores.documents.open({ projectId, name })
  if (typeof opened !== 'object') throw new Error(`Did not open: ${String(opened)}`)
  return opened.docId
}

/**
 * Asks for a document as a page of `user`, without waiting for it.
 * @param project that the page shows, or null for one that does not say
 */
function connect(id: string, user = ADA, project: string | null = SCRATCH): LivePage {
  const query = project === null ? '' : `?project=${project}`
  const page = connectPage(id, port, { origin: ORIGIN, headers: { cookie: user } }, query)
  pages.push(page)
  return page
}

/** Opens a file of Ada's Scratch project, on a page of hers. */
async function open(name: string): Promise<LivePage> {
  const page = connect(await idOf(name))
  await vi.waitFor(() => { expect(page.provider.synced).toBe(true) })
  return page
}

/** Opens a file on a page of `user` that shows its project. */
async function openIn(project: string, name: string, user = ADA): Promise<LivePage> {
  const page = connect(await idOf(name, project), user, project)
  await vi.waitFor(() => { expect(page.provider.synced).toBe(true) })
  return page
}

const allRead = (expected: string, ...all: LivePage[]) =>
  vi.waitFor(() => { expect(all.map(({ text }) => text())).toEqual(all.map(() => expected)) })

describe('a file that is open on two pages', () => {
  test('has the edits of both, and is stored', async () => {
    await put('a.scm', '1\n2\n')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    here.type('1 here\n2\n')
    there.type('1\n2 there\n')
    await allRead('1 here\n2 there\n', here, there)
    await Promise.all([toldStored(here), toldStored(there)])
    expect(await stored('a.scm')).toBe('1 here\n2 there\n')
  })

  test('shows both what something saves as a whole', async () => {
    await put('a.scm', 'one')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    await put('a.scm', 'one, two')
    await allRead('one, two', here, there)
    await toldStored(here)
  })

  test('tells both of its new name, and goes on', async () => {
    await put('a.scm', 'one')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    await stores.documents.rename(file('a.scm'), 'b.scm')
    for (const page of [here, there]) {
      await vi.waitFor(() => {
        expect(page.said).toContainEqual({ is: 'renamed', name: 'b.scm' })
      })
    }
    here.type('two')
    await allRead('two', there)
    await toldStored(there)
    expect(await stored('b.scm')).toBe('two')
  })

  test('is closed for both when it is deleted', async () => {
    await put('a.scm', 'one')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    await stores.documents.remove(file('a.scm'), new Date())
    for (const page of [here, there]) {
      await vi.waitFor(() => { expect(page.closed).toEqual(['gone']) })
    }
  })

  test('tells whoever opens it what is stored, without an edit', async () => {
    await put('a.scm', 'one')
    await toldStored(await open('a.scm'))
  })
})

describe('pinning', () => {
  test('stores the file and keeps a version, before it is answered', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    page.type('two')
    page.send({ is: 'store', n: 7, version: 'forced' })
    await vi.waitFor(() => { expect(page.said).toContainEqual({ is: 'answer', n: 7, isStored: true }) })
    expect(await stored('a.scm')).toBe('two')
    const { snapshots } = await stores.history.index(SCRATCH, 'a.scm')
    expect(await stores.history.read(SCRATCH, 'a.scm', snapshots[0].id)).toBe('two')
  })

  test('is not done by asking only to store', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    for (const [n, contents] of ['two', 'three'].entries()) {
      page.type(contents)
      page.send({ is: 'store', n, version: 'due' })
      await vi.waitFor(() => { expect(page.said).toContainEqual({ is: 'answer', n, isStored: true }) })
      expect(await stored('a.scm')).toBe(contents)
    }
    // The first was due, and the next is a minute later.
    expect((await stores.history.index(SCRATCH, 'a.scm')).snapshots).toHaveLength(1)
  })

  test('again is answered without the database, until there is something new', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    const record = vi.spyOn(stores.history, 'record')
    const pin = async (n: number) => {
      page.send({ is: 'store', n, version: 'forced' })
      await vi.waitFor(() => { expect(page.said).toContainEqual({ is: 'answer', n, isStored: true }) })
    }
    page.type('two')
    await pin(1)
    // The first time, also for what it held before.
    expect(record).toHaveBeenCalledTimes(2)
    await pin(2)
    await pin(3)
    expect(record).toHaveBeenCalledTimes(2)
    page.type('three')
    await pin(4)
    expect(record).toHaveBeenCalledTimes(3)
  })

  test('that adds no version still says that the text is stored', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const page = await open('a.scm')
    vi.spyOn(stores.history, 'record').mockRejectedValueOnce(new Error('locked'))
    page.type('two')
    page.send({ is: 'store', n: 1, version: 'forced' })
    await vi.waitFor(() => { expect(page.said.at(-1)?.is).toBe('answer') })
    expect(page.said.map(({ is }) => is)).not.toContain('unstored')
    await toldStored(page)
  })

  test('says so if it did not work, only to the page that asked', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    vi.spyOn(stores.history, 'record').mockRejectedValueOnce(new Error('locked'))
    here.type('two')
    here.send({ is: 'store', n: 1, version: 'forced' })
    await vi.waitFor(() => { expect(here.said).toContainEqual({ is: 'answer', n: 1, isStored: false }) })
    expect(there.said.map(({ is }) => is)).not.toContain('answer')
  })

  test.each(['', 'store', 'null', '{"is":"store"', '{"is":"other","n":1}'])(
    'any other message does no harm (%s)', async (payload) => {
      await put('a.scm', 'one')
      const page = await open('a.scm')
      page.provider.sendStateless(payload)
      page.type('two')
      await toldStored(page)
      expect(new Set(page.said.map(({ is }) => is))).toEqual(new Set(['renamed', 'stored']))
    })
})

describe('a file does not open', () => {
  /** @returns why not, for a page of `user` */
  async function refusal(id: string, user = ADA, project?: string | null): Promise<string> {
    const page = connect(id, user, project)
    await vi.waitFor(() => { expect(page.closed).not.toEqual([]) })
    expect(page.text()).toBe('')
    return page.closed[0]
  }

  test('for anyone else, nor if there is none', async () => {
    await put('a.scm', 'one')
    const id = await idOf('a.scm')
    expect(await refusal(id, GRACE)).toBe('replaced')
    expect(await refusal('none')).toBe('replaced')
  })

  test('for anyone else, while its owner has it open', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    expect(await refusal(await idOf('a.scm'), GRACE)).toBe('replaced')
    page.type('two')
    await toldStored(page)
  })

  test('on a page that shows another project', async () => {
    await put('a.scm', 'one')
    const id = await idOf('a.scm')
    const lab = await makeLab()
    expect(await refusal(id, ADA, lab)).toBe(`moved:${SCRATCH}`)
    // Nor on one that does not say.
    expect(await refusal(id, ADA, null)).toBe(`moved:${SCRATCH}`)
    // Nor is anyone else told where it is.
    expect(await refusal(id, GRACE, lab)).toBe('replaced')
    expect(await refusal(id, GRACE, SCRATCH)).toBe('replaced')
  })

  test('while the database is away, and does later', async () => {
    const logged = vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const id = await idOf('a.scm')
    for (const method of ['projectOf', 'read'] as const) {
      vi.spyOn(stores.documentStore, method).mockRejectedValueOnce(new Error('away'))
      expect(await refusal(id)).toBe('unavailable')
    }
    vi.spyOn(stores.projects, 'roleOf').mockRejectedValueOnce(new Error('away'))
    expect(await refusal(id)).toBe('unavailable')
    expect(logged).toHaveBeenCalled()
    await open('a.scm')
  })
})

describe('a file of a project that is shared', () => {
  let lab: string
  let inLab: { projectId: string; name: string }

  beforeEach(async () => {
    lab = await makeLab()
    inLab = { projectId: lab, name: 'a.scm' }
    await stores.documents.write(inLab, new TextEncoder().encode('one'))
  })

  const idInLab = () => idOf('a.scm', lab)
  const open = (user = ADA) => openIn(lab, 'a.scm', user)
  const storedInLab = () => stored('a.scm', lab)

  /** Lets `user` into the project, as one of its links does. */
  async function share(access: Access, user = GRACE) {
    await stores.shares.addLink(lab, access)
    const { links } = await stores.shares.sharingOf(lab)
    await stores.shares.follow(user, links[access] ?? '')
  }

  const answered = ({ said }: LivePage) =>
    vi.waitFor(() => { expect(said.map(({ is }) => is)).toContain('answer') })

  /** Has a page send an edit as soon as it may, before it has the text. */
  function typeEarly(page: LivePage): LivePage {
    page.provider.on('authenticated', () => { page.type('INTRUDER') })
    return page
  }

  /** Checks that a page got nothing from the file, and put nothing into it. */
  async function toldNothing(page: LivePage) {
    await new Promise((resolve) => setTimeout(resolve, 100))
    expect([page.text(), page.said]).toEqual(['INTRUDER', []])
    const bytes = await stores.documents.read(inLab)
    expect(new TextDecoder().decode(bytes)).toBe('one')
  }

  test('is edited by both', async () => {
    await share('edit')
    const [ada, grace] = [await open(), await open(GRACE)]
    grace.type('one, two')
    await allRead('one, two', ada)
    ada.type('zero, one, two')
    await allRead('zero, one, two', grace)
    await Promise.all([toldStored(ada), toldStored(grace)])
    expect(await storedInLab()).toBe('zero, one, two')
  })

  test('is only seen by whoever may only view it', async () => {
    await share('view')
    const [ada, grace] = [await open(), await open(GRACE)]
    ada.type('two')
    await allRead('two', grace)
    grace.type('two, by Grace')
    grace.send({ is: 'store', n: 1, version: 'forced' })
    await answered(grace)
    // And not either when it comes back with what it has.
    grace.provider.configuration.websocketProvider.disconnect()
    void grace.provider.configuration.websocketProvider.connect()
    await vi.waitFor(() => { expect(grace.provider.synced).toBe(true) })
    ada.type('two, three')
    await toldStored(ada)
    expect([ada.text(), await storedInLab()]).toEqual(['two, three', 'two, three'])
    expect(grace.closed).toEqual([])
  })

  test('is not checked for what they send, which it does not take', async () => {
    await share('view')
    const [ada, grace] = [await open(), await open(GRACE)]
    sendEdit(grace, new Uint8Array([255, 255, 255]))
    ada.type('two')
    await allRead('two', grace)
    expect(grace.closed).toEqual([])
    expect(grace.provider.synced).toBe(true)
  })

  // Of what a page sends first, Hocuspocus reads all, to say whether it is there already.
  test('is not open to one of them who brings what is not text', async () => {
    await share('view')
    const page = connect(await idInLab(), GRACE, lab)
    page.provider.document.getMap('other').set('a', 1)
    await vi.waitFor(() => { expect(page.closed).toEqual(['refused']) })
  })

  test('gets no version from whoever may only view it', async () => {
    await share('view')
    const [ada, grace] = [await open(), await open(GRACE)]
    ada.type('two')
    await toldStored(ada)
    ada.type('three')
    await allRead('three', grace)
    grace.send({ is: 'store', n: 1, version: 'forced' })
    await answered(grace)
    expect((await stores.history.index(lab, 'a.scm')).snapshots).toHaveLength(1)
  })

  test('is closed for whoever is removed, and for nobody else', async () => {
    const ALAN = 'user-alan'
    await share('edit')
    await share('edit', ALAN)
    const id = await idInLab()
    const [ada, grace, alan] = [
      await open(), await open(GRACE), await open(ALAN)]
    grace.type('one, by Grace')
    await allRead('one, by Grace', ada, alan)

    await stores.shares.remove(lab, GRACE)
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    grace.type('one, by Grace again')
    alan.type('one, by Alan')
    await allRead('one, by Alan', ada)
    await toldStored(alan)
    expect([ada.closed, alan.closed]).toEqual([[], []])
    const again = connect(id, GRACE, lab)
    await vi.waitFor(() => { expect(again.closed).toEqual(['replaced']) })
    expect(again.text()).toBe('')
  })

  test('is closed for whoever leaves, and for everyone when it no longer is', async () => {
    await share('edit')
    const grace = await open(GRACE)
    await stores.shares.leave(GRACE, lab)
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })

    await share('view')
    const [ada, again] = [await open(), await open(GRACE)]
    await stores.shares.remove(lab)
    await vi.waitFor(() => { expect(again.closed).toEqual(['replaced']) })
    expect(ada.closed).toEqual([])
  })

  test('tells everyone else that the project has other people', async () => {
    await put('b.scm', '')
    const [ada, elsewhere] = [await open(), await openIn(SCRATCH, 'b.scm')]
    const isTold = (times: number) => vi.waitFor(() => {
      expect(ada.said.filter(({ is }) => is === 'project-changed')).toHaveLength(times)
    })
    await share('edit')
    await isTold(1)
    await stores.shares.leave(GRACE, lab)
    await isTold(2)
    expect(elsewhere.said).not.toContainEqual({ is: 'project-changed' })
  })

  test('is opened again by whoever may edit it from now on', async () => {
    await share('view')
    const grace = await open(GRACE)
    await share('edit')
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    const again = await open(GRACE)
    again.type('two')
    await toldStored(again)
    expect(await storedInLab()).toBe('two')
    // Nothing more to be had from the other link.
    await share('view')
    expect(again.closed).toEqual([])
  })

  test('is not shown to whoever is removed while it loads', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await share('edit')
    const id = await idInLab()
    const found = await stores.documentStore.read(id)
    vi.spyOn(stores.documentStore, 'read').mockImplementationOnce(async () => {
      await stores.shares.remove(lab, GRACE)
      return found
    })
    // Which they do before they have anything.
    const grace = typeEarly(connect(id, GRACE, lab))
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    await toldNothing(grace)
  })

  test('is not shown to whoever is removed just as they come in', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await share('edit')
    const ada = await open()
    vi.spyOn(stores.projects, 'roleOf').mockImplementationOnce(async () => {
      await stores.shares.remove(lab, GRACE)
      return 'edit'
    })
    const grace = typeEarly(connect(await idInLab(), GRACE, lab))
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    await toldNothing(grace)
    ada.type('two')
    await toldStored(ada)
    expect(await storedInLab()).toBe('two')
  })

  test('takes no edit that arrives while someone is being removed', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await share('edit')
    const [ada, grace] = [await open(), await open(GRACE)]
    vi.spyOn(stores.projects, 'roleOf').mockImplementation(async (userId) => {
      if (userId !== GRACE) return 'owner'
      // Long enough for the edit to arrive before she is sent away.
      await new Promise((resolve) => setTimeout(resolve, 200))
      return undefined
    })
    const removing = stores.shares.remove(lab, GRACE)
    await new Promise((resolve) => setTimeout(resolve, 50))
    grace.type('INTRUDER')
    await removing
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    expect(ada.text()).toBe('one')
    ada.type('one, two')
    await toldStored(ada)
    expect(await storedInLab()).toBe('one, two')
  })

  test('is closed for whoever is removed, also if the answer of the database is lost',
    async () => {
      await share('edit')
      const grace = await open(GRACE)
      const { sharingStore } = stores
      const remove = sharingStore.remove.bind(sharingStore)
      vi.spyOn(sharingStore, 'remove').mockImplementationOnce(async (...args) => {
        await remove(...args)
        throw new Error('lost')
      })
      await expect(stores.shares.remove(lab, GRACE)).rejects.toThrow('lost')
      await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    })

  test('is not checked for others as someone comes or goes', async () => {
    await share('edit')
    await share('edit', 'user-alan')
    const pages = [await open(), await open('user-alan')]
    const asking = vi.spyOn(stores.projects, 'roleOf')
    await stores.shares.remove(lab, GRACE)
    await share('view')
    await stores.shares.leave(GRACE, lab)
    // As when a class follows a link, and the database does not answer for one of them.
    expect(new Set(asking.mock.calls.map(([userId]) => userId))).toEqual(new Set([GRACE]))
    expect(pages.map(({ closed }) => closed)).toEqual([[], []])
  })

  test('is closed until it can be told who may open it, and then comes back', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await share('edit')
    const [ada, grace] = [await open(), await open(GRACE)]
    const asking = vi.spyOn(stores.projects, 'roleOf').mockRejectedValue(new Error('away'))
    await stores.shares.remove(lab)
    await vi.waitFor(() => {
      expect([ada.closed, grace.closed]).toEqual([['unavailable'], ['unavailable']])
    })
    ada.type('two')

    asking.mockRestore()
    for (const { provider } of [ada, grace]) void provider.authenticate()
    await toldStored(ada)
    expect(await storedInLab()).toBe('two')
    expect(grace.closed).toEqual(['unavailable', 'replaced'])
  })
})

describe('a file of someone whose account is full', () => {
  const fill = (isFull: boolean) =>
    vi.spyOn(stores.projects, 'usageOf')
      .mockResolvedValue({ projects: 1, bytes: MAX_ACCOUNT_BYTES + (isFull ? 1 : 0) })

  test('can only be looked at, until there is room', async () => {
    await put('a.scm', 'one')
    fill(true)
    const page = await open('a.scm')
    expect(page.provider.authorizedScope).toBe('readonly')
    expect(page.text()).toBe('one')
    page.provider.destroy()
    fill(false)
    expect((await open('a.scm')).provider.authorizedScope).toBe('read-write')
  })

  test('is closed as it gets full, with all that was typed', async () => {
    await put('a.scm', 'one')
    fill(false)
    const page = await open('a.scm')
    fill(true)
    page.type('one two')
    await vi.waitFor(async () => { expect(await stored('a.scm')).toBe('one two') }, 5000)
    await vi.waitFor(() => { expect(page.closed).toEqual(['replaced']) })
    expect((await open('a.scm')).provider.authorizedScope).toBe('readonly')
  })
})

describe('a file of a project in a lab', () => {
  const PROF = 'user-prof'
  const SAM = 'user-sam'
  let lab: string
  let link: string
  let project: string

  beforeEach(async () => {
    for (const id of [PROF, SAM]) stores.projects.instructors.add(id)
    const made = await stores.labs.create(PROF, 'Lab 3', null)
    lab = made?.id ?? ''
    link = made?.link ?? ''
    await stores.labs.addStaff(lab, SAM)
    project = (await stores.labs.start(ADA, link))?.id ?? ''
    await stores.documents.write(
      { projectId: project, name: 'a.scm' }, new TextEncoder().encode('one'))
  })

  /** Has Ada, and those who run the lab, open the file. */
  const openAll = () =>
    Promise.all([ADA, PROF, SAM].map((user) => openIn(project, 'a.scm', user)))

  test('is edited by its instructors, who are seen then and named', async () => {
    const [ada, prof] = await openAll()
    prof.type('two')
    await allRead('two', ada)
    prof.provider.setAwarenessField('user', {})
    await vi.waitFor(() => {
      const people = [...ada.provider.awareness?.getStates().values() ?? []]
        .map((state) => (state as Presence).user?.name)
      expect(people).toContain(`${PROF} Lovelace`)
    })
    await stores.documents.store(prof.provider.configuration.name, 'forced')
    const { snapshots } = await stores.history.index(project, 'a.scm')
    expect(snapshots[0].authors?.map(({ id }) => id)).toEqual([PROF])
  })

  const projectChanged = ({ said }: LivePage) => said.some(({ is }) => is === 'project-changed')

  test('is closed for an instructor who does not run it any more, and for nobody else', async () => {
    const [ada, prof, sam] = await openAll()
    await stores.labs.removeStaff(lab, SAM)
    await vi.waitFor(() => { expect(sam.closed).toEqual(['replaced']) })
    // Who are told that somebody else sees the project now.
    await vi.waitFor(() => { expect([ada, prof].map(projectChanged)).toEqual([true, true]) })
    sam.type('mine')
    ada.type('two')
    await allRead('two', ada, prof)
    expect([ada.closed, prof.closed]).toEqual([[], []])
  })

  test.each([
    ['the lab is deleted', () => stores.labs.remove(lab)],
    ['the project is taken out', async () => {
      await stores.labs.endLink(lab)
      await stores.labs.takeOut(project)
    }],
  ])('is closed for all of them when %s', async (_, change) => {
    const [ada, ...instructors] = await openAll()
    await change()
    await vi.waitFor(() => {
      expect(instructors.map(({ closed }) => closed)).toEqual([['replaced'], ['replaced']])
    })
    expect(ada.closed).toEqual([])
    ada.type('two')
    await toldStored(ada)
  })

  test('tells every student of who is added, and of a new name of the lab', async () => {
    const theirs = (await stores.labs.start(GRACE, link))?.id ?? ''
    await stores.documents.write(
      { projectId: theirs, name: 'a.scm' }, new TextEncoder().encode('one'))
    const students = [await openIn(project, 'a.scm'), await openIn(theirs, 'a.scm', GRACE)]
    await stores.documents.write(
      { projectId: await makeLab(), name: 'b.scm' }, new TextEncoder().encode('one'))
    const elsewhere = await openIn('lab', 'b.scm')
    for (const change of [
      () => stores.labs.rename(lab, 'Lab 4'),
      () => stores.labs.removeStaff(lab, SAM),
      () => stores.labs.addStaff(lab, SAM),
    ]) {
      for (const { said } of students) said.length = 0
      await change()
      await vi.waitFor(() => { expect(students.map(projectChanged)).toEqual([true, true]) })
    }
    expect(projectChanged(elsewhere)).toBe(false)
  })

  test.each([
    ['removeStaff', () => stores.labs.removeStaff(lab, SAM)],
    ['takeOut', async () => {
      await stores.labs.endLink(lab)
      await stores.labs.takeOut(project)
    }],
  ] as const)('is closed also if the answer of the database is lost: %s', async (name, change) => {
    const [, , sam] = await openAll()
    const act = stores.labStore[name].bind(stores.labStore) as (...args: string[]) => Promise<never>
    vi.spyOn(stores.labStore, name).mockImplementationOnce(async (...args: string[]) => {
      await act(...args)
      throw new Error('lost')
    })
    await expect(change()).rejects.toThrow('lost')
    await vi.waitFor(() => { expect(sam.closed).toEqual(['replaced']) })
  })

  // As an administrator does, with another process.
  test('is closed before long if something else than this server takes it away', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await stop()
    await start(50)
    const [ada, prof, sam] = await openAll()
    const roleOf = vi.spyOn(stores.projects, 'roleOf').mockRejectedValue(new Error('away'))
    stores.projects.instructors.delete(SAM)
    await vi.waitFor(() => { expect(roleOf.mock.calls.length).toBeGreaterThan(5) })
    // While that cannot be told, everyone may stay.
    expect([ada, prof, sam].map(({ closed }) => closed)).toEqual([[], [], []])
    roleOf.mockRestore()
    await vi.waitFor(() => { expect(sam.closed).toEqual(['replaced']) })
    ada.type('two')
    await allRead('two', ada, prof)
    expect([ada.closed, prof.closed]).toEqual([[], []])
  })
})

/** Has `page` say `state` of the client that `client` is, or that it has left. */
function pretend(page: LivePage, client: number, state: Presence | null) {
  const forged = new Awareness(new Y.Doc())
  forged.clientID = client
  forged.states.set(client, state ?? {})
  forged.meta.set(client, { clock: 1000, lastUpdated: 0 })
  if (state === null) forged.states.delete(client)
  const update = encodeAwarenessUpdate(forged, [client])
  forged.destroy()
  if (page.provider.awareness === null) return
  applyAwarenessUpdate(page.provider.awareness, update, 'this page')
}

/** Has `page` leave while the database hangs for some time, and then fails. */
async function leaveWhileItHangs({ provider }: LivePage, ms: number) {
  const record = vi.spyOn(stores.history, 'record').mockImplementationOnce(async () => {
    await new Promise((resolve) => setTimeout(resolve, ms))
    throw new Error('away')
  })
  provider.destroy()
  await vi.waitFor(() => { expect(record.mock.settledResults.at(0)?.type).toBe('rejected') })
}

describe('a page that watches a lab', () => {
  const PROF = 'user-prof'
  const SAM = 'user-sam'
  let lab: string
  let link: string
  let project: string

  beforeEach(async () => {
    for (const id of [PROF, SAM]) stores.projects.instructors.add(id)
    const made = await stores.labs.create(PROF, 'Lab 3', null)
    lab = made?.id ?? ''
    link = made?.link ?? ''
    await stores.labs.addStaff(lab, SAM)
    project = (await stores.labs.start(ADA, link))?.id ?? ''
    await save('one')
  })

  const save = (contents: string, author?: string) =>
    stores.documents.write(
      { projectId: project, name: 'a.scm' }, new TextEncoder().encode(contents), undefined, author)

  /** Asks for a file of a project as a page of `user` that watches a lab. */
  async function askToWatch(user = PROF, inLab = lab, projectId = project, silenceMs?: number) {
    const page = connectPage(
      await idOf('a.scm', projectId), port, { origin: ORIGIN, headers: { cookie: user } },
      `?lab=${inLab}`, silenceMs)
    pages.push(page)
    return page
  }

  async function watch(...asked: Parameters<typeof askToWatch>) {
    const page = await askToWatch(...asked)
    await vi.waitFor(() => { expect(page.provider.synced).toBe(true) })
    return page
  }

  const cursorAt = (page: LivePage, index: number) => {
    const place = Y.createRelativePositionFromTypeIndex(textIn(page.provider.document), index)
    page.provider.setAwarenessField('cursor', { anchor: place, head: place })
  }

  const clientOf = ({ provider }: LivePage) => provider.document.clientID
  const isUnloaded = (page: LivePage) =>
    vi.waitFor(() => {
      expect(stores.documents.statusOf(page.provider.configuration.name)).toBeUndefined()
    })

  test('has the text, what is typed from then on, and who is there', async () => {
    const ada = await openIn(project, 'a.scm')
    const prof = await watch()
    expect(prof.text()).toBe('one')
    ada.type('two')
    cursorAt(ada, 1)
    await allRead('two', prof)
    await vi.waitFor(() => {
      const state = prof.provider.awareness?.getStates().get(clientOf(ada)) as Presence | undefined
      expect([state?.user?.id, state?.cursor === null]).toEqual([ADA, false])
    })
  })

  // A lab can have hundreds of files, and the page asks again for those that take too long.
  test('has all files opened at once, and none of it is counted as work for them', async () => {
    const spend = vi.spyOn(FairShare.prototype, 'spend')
    const prof = await watch()
    await save('two')
    await allRead('two', prof)
    await toldStored(prof)
    const spent = spend.mock.calls.map(([, ms]) => ms)
    expect(spent.reduce((sum, ms) => sum + ms, 0)).toBe(0)
    // Nor much meanwhile, or hundreds of files would wait for each other.
    expect(Math.max(...spent)).toBeLessThan(1)
  })

  test('is counted as work for whoever may not watch the lab', async () => {
    const spend = vi.spyOn(FairShare.prototype, 'spend')
    const grace = await askToWatch(GRACE)
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    expect(spend.mock.calls.reduce((sum, [, ms]) => sum + ms, 0)).toBeGreaterThan(0)
  })

  // In turns, no file would be there until all are, and the page gives up after some seconds.
  test('does not have to wait its turn for each thing that it asks', async () => {
    const opened = vi.spyOn(LiveTraffic.prototype, 'open')
    await watch()
    expect(opened.mock.lastCall?.at(-1)).toBe(false)
    await openIn(project, 'a.scm')
    expect(opened.mock.lastCall?.at(-1)).toBe(true)
  })

  test('is not among the people who have a file open', async () => {
    const pages = [await openIn(project, 'a.scm'), await openIn(project, 'a.scm')]
    await watch()
    expect(documents.peopleHere()).toBe(1)
    await openIn(project, 'a.scm', PROF)
    expect(documents.peopleHere()).toBe(2)
    for (const page of pages) page.provider.destroy()
    await vi.waitFor(() => { expect(documents.peopleHere()).toBe(1) })
  })

  test('leaves no sign on the page of a student, whatever it does', async () => {
    const ada = await openIn(project, 'a.scm')
    const full = await openIn(project, 'a.scm', PROF)
    cursorAt(ada, 1)
    cursorAt(full, 2)
    // Which shows that the test can see one.
    await vi.waitFor(() => { expect([...ada.heardOf]).toContain(clientOf(full)) })
    full.provider.destroy()
    await vi.waitFor(() => { expect(ada.provider.awareness?.getStates().size).toBe(1) })
    ada.heardOf.clear()
    ada.said.length = 0

    const prof = await watch()
    prof.provider.setAwarenessField('user', { name: 'Prof' })
    cursorAt(prof, 1)
    // As if it were the student, who is still there.
    pretend(prof, clientOf(ada), { edits: 9 })
    pretend(prof, clientOf(ada), null)
    prof.type('mine')
    prof.send({ is: 'store', n: 1, version: 'forced' })
    await vi.waitFor(() => {
      expect(prof.said.filter(({ is }) => is === 'watching').length).toBeGreaterThan(1)
    })
    prof.provider.destroy()

    // Anything that was said before this has arrived by then.
    const other = await openIn(project, 'a.scm')
    other.type('two')
    await allRead('two', ada)
    await toldStored(ada)
    // Not even of itself, as it would if something else had been said of it.
    expect([...ada.heardOf]).toEqual([])
    expect(new Set(ada.said.map(({ is }) => is))).toEqual(new Set(['stored']))
    expect([ada.closed, prof.said.some(({ is }) => is === 'answer')]).toEqual([[], false])
  })

  test('may be of an instructor who may edit it too, and still only reads', async () => {
    const own = (await stores.labs.start(PROF, link))?.id ?? ''
    await stores.documents.write(
      { projectId: own, name: 'a.scm' }, new TextEncoder().encode('one'))
    const [full, watching] = [
      await openIn(own, 'a.scm', PROF),
      // Also if its address names the project as well.
      await watch(PROF, `${lab}&project=${own}`, own),
    ]
    watching.type('mine')
    full.type('two')
    await toldStored(full)
    expect([full.text(), await stored('a.scm', own)]).toEqual(['two', 'two'])
    // Also once who has the project was looked up again.
    await stores.documents.accessChanged(own)
    full.type('three')
    await toldStored(full)
    expect(watching.closed).toEqual([])
  })

  test('is not let in to anything else', async () => {
    const other = await stores.labs.create(PROF, 'Lab 4', null)
    await stores.projects.create({ id: 'plain', ownerId: PROF, name: 'Plain' })
    await stores.documents.write(
      { projectId: 'plain', name: 'a.scm' }, new TextEncoder().encode('one'))
    stores.projects.instructors.add('user-kim')
    const refused = [
      await askToWatch(PROF, other?.id),
      await askToWatch(PROF, lab, 'plain'),
      await askToWatch(PROF, 'none'),
      await askToWatch(PROF, ''),
      await askToWatch(ADA),
      await askToWatch('user-kim'),
    ]
    await vi.waitFor(() => {
      expect(refused.map(({ closed }) => closed)).toEqual(refused.map(() => ['replaced']))
    })
    expect(refused.map(({ text }) => text())).toEqual(refused.map(() => ''))
  })

  test.each([
    ['the lab is deleted', () => stores.labs.remove(lab), ['replaced']],
    ['they do not run it any more', () => stores.labs.removeStaff(lab, SAM), ['replaced']],
    ['the project is taken out', async () => {
      await stores.labs.endLink(lab)
      await stores.labs.takeOut(project)
    }, ['replaced']],
    ['only its name changes', () => stores.labs.rename(lab, 'Lab 4'), []],
  ])('has its files closed if %s', async (_, change, closed) => {
    const [ada, sam] = [await openIn(project, 'a.scm'), await watch(SAM)]
    await change()
    await vi.waitFor(() => { expect(ada.said.some(({ is }) => is === 'project-changed')).toBe(true) })
    await vi.waitFor(() => { expect(sam.closed).toEqual(closed) })
    expect(ada.closed).toEqual([])
  })

  test('stays connected while nobody types, as long as it says that it is here', async () => {
    const prof = await watch(PROF, lab, project, 400)
    const onDisconnect = vi.fn()
    prof.provider.on('disconnect', onDisconnect)
    const saying = setInterval(() => { prof.provider.setAwarenessField('at', Date.now()) }, 100)
    await new Promise((resolve) => setTimeout(resolve, 1500))
    clearInterval(saying)
    expect(onDisconnect).not.toHaveBeenCalled()
    // Which it does not otherwise, or this would show nothing.
    await vi.waitFor(() => { expect(onDisconnect).toHaveBeenCalled() }, { timeout: 5000 })
  })

  // ---------- the history ----------

  /** @returns the versions of the file with who made them, the newest first */
  async function versions() {
    const { snapshots } = await stores.history.index(project, 'a.scm')
    return Promise.all(snapshots.map(async ({ id, authors }) => ({
      contents: await stores.history.read(project, 'a.scm', id),
      by: authors?.map((author) => author.id),
    })))
  }

  test('changes nothing in the history of a file, nor when that is written', async () => {
    const histories = []
    for (const isWatched of [false, true]) {
      project = (await stores.labs.start(isWatched ? GRACE : ADA, link))?.id ?? ''
      const student = isWatched ? GRACE : ADA
      await save('one')
      const prof = isWatched ? await watch() : undefined
      const page = await openIn(project, 'a.scm', student)
      page.type('two')
      await toldStored(page)
      prof?.send({ is: 'store', n: 1, version: 'forced' })
      page.type('three')
      await toldStored(page)
      await save('four', student)
      await allRead('four', page)
      page.type('five')
      await allRead('five', page)
      page.provider.destroy()
      await vi.waitFor(async () => { expect((await versions())[0].contents).toBe('five') })
      const atLeaving = await versions()
      if (prof !== undefined) {
        await new Promise((resolve) => setTimeout(resolve, 50))
        prof.provider.destroy()
        await isUnloaded(prof)
      }
      expect(await versions()).toEqual(atLeaving)
      histories.push(atLeaving.map(({ contents, by }) =>
        [contents, by?.map((id) => id === student ? 'student' : id)]))
    }
    expect(histories[1]).toEqual(histories[0])
    expect(histories[0].length).toBeGreaterThan(1)
  })

  test.each([
    ['it leaves', false],
    ['the server stops', true],
  ])('adds no version of what is saved whole, now or as %s', async (_, isStopping) => {
    vi.useFakeTimers({ toFake: ['Date'] })
    const store = vi.spyOn(stores.documents, 'store')
    const prof = await watch()
    await save('two', ADA)
    await save('three', ADA)
    await allRead('three', prof)
    const before = await versions()
    expect(before[0].contents).toBe('two')
    // By when it would be time for one, if anybody had it open to edit it.
    vi.setSystemTime(Date.now() + MERGE_WINDOW_MS)
    await vi.waitFor(() => { expect(store).toHaveBeenCalled() })
    expect(await versions()).toEqual(before)
    if (isStopping) {
      await stop()
      await start()
    } else {
      prof.provider.destroy()
      await isUnloaded(prof)
    }
    expect(await versions()).toEqual(before)
    expect(await stored('a.scm', project)).toBe('three')
  })

  test.each([
    ['', false],
    [', also if it has left meanwhile', true],
  ])('has the version of a student who left added once that works%s', async (_, isLeaving) => {
    vi.spyOn(console, 'error').mockReturnValue()
    const [ada, prof] = [await openIn(project, 'a.scm'), await watch()]
    ada.type('two')
    await toldStored(ada)
    ada.type('three')
    await allRead('three', prof)
    const record = vi.spyOn(stores.history, 'record').mockRejectedValue(new Error('away'))
    ada.provider.destroy()
    await vi.waitFor(() => { expect(record.mock.calls.length).toBeGreaterThan(1) })
    if (isLeaving) {
      prof.provider.destroy()
      const calls = record.mock.calls.length
      await vi.waitFor(() => { expect(record.mock.calls.length).toBeGreaterThan(calls + 2) })
    }
    expect((await versions())[0]?.contents).not.toBe('three')
    record.mockRestore()
    await vi.waitFor(async () => {
      expect((await versions())[0]).toEqual({ contents: 'three', by: [ADA] })
    })
    expect(prof.closed).toEqual([])
  })

  test('has that version added also if the database hung as the student left', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    const [ada, prof] = [await openIn(project, 'a.scm'), await watch()]
    ada.type('two')
    await toldStored(ada)
    ada.type('three')
    await allRead('three', prof)
    // Within which the file is stored once more, as is due after an edit.
    await leaveWhileItHangs(ada, 700)
    await vi.waitFor(async () => {
      expect((await versions())[0]).toEqual({ contents: 'three', by: [ADA] })
    })
  })

  test('has no other version added as it leaves, once a student who left has theirs', async () => {
    const [ada, prof] = [await openIn(project, 'a.scm'), await watch()]
    ada.type('two')
    await toldStored(ada)
    const leave = vi.spyOn(stores.documents, 'leave')
    ada.provider.destroy()
    await vi.waitFor(() => { expect(leave.mock.settledResults.at(-1)?.type).toBe('fulfilled') })
    leave.mockClear()
    await save('three', ADA)
    prof.provider.destroy()
    await isUnloaded(prof)
    expect(leave).not.toHaveBeenCalled()
  })

  test('has none added while another page of the student has it open', async () => {
    const [ada, again] = [await openIn(project, 'a.scm'), await openIn(project, 'a.scm')]
    await watch()
    const leave = vi.spyOn(stores.documents, 'leave')
    ada.type('two')
    await allRead('two', again)
    ada.provider.destroy()
    again.type('three')
    await toldStored(again)
    expect(leave).not.toHaveBeenCalled()
    again.provider.destroy()
    await vi.waitFor(() => { expect(leave).toHaveBeenCalledOnce() })
  })
})

describe('the people who have a file open', () => {
  /** @returns what `page` knows of everyone else, by name */
  function others({ provider }: LivePage): Partial<Record<string, Presence>> {
    const { awareness } = provider
    if (awareness === null) throw new Error('It does not say who is there')
    return Object.fromEntries([...awareness.getStates() as Map<number, Presence>]
      .filter(([client]) => client !== awareness.clientID)
      .map(([, { user, ...rest }]) => [user?.name ?? '', rest]))
  }

  const cursorAt = (clock: number) => {
    const place = { tname: TEXT_NAME, item: { client: 1, clock }, assoc: 0 }
    return { anchor: place, head: place }
  }
  const AT_TOP = { cursor: cursorAt(0), edits: 0 }

  let lab: string

  beforeEach(async () => {
    lab = await makeLab()
    await stores.documents.write({ projectId: lab, name: 'a.scm' }, new TextEncoder().encode('one'))
    await stores.shares.addLink(lab, 'view')
    const { links } = await stores.shares.sharingOf(lab)
    await stores.shares.follow(GRACE, links.view ?? '')
  })

  const openBoth = () =>
    Promise.all([openIn(lab, 'a.scm'), openIn(lab, 'a.scm', GRACE)])

  test('are told of each other, those who only view it included', async () => {
    const [ada, grace] = await openBoth()
    ada.provider.setAwarenessField('cursor', AT_TOP.cursor)
    grace.provider.setAwarenessField('edits', 1)
    await vi.waitFor(() => {
      expect(others(grace)).toEqual({ 'user-ada Lovelace': AT_TOP })
      expect(others(ada)).toEqual({ 'user-grace Lovelace': { cursor: null, edits: 1 } })
    })
    grace.provider.destroy()
    await vi.waitFor(() => { expect(others(ada)).toEqual({}) })
  })

  test('are named in the history if they have edited it', async () => {
    await stores.shares.addLink(lab, 'edit')
    const { links } = await stores.shares.sharingOf(lab)
    await stores.shares.follow(GRACE, links.edit ?? '')
    const [ada, grace] = await openBoth()

    let n = 0
    for (const [author, text] of [[ada, 'by Ada'], [grace, 'by Grace']] as const) {
      author.type(text)
      await allRead(text, ada, grace)
      // Whoever asks for the version.
      ada.send({ is: 'store', n: ++n, version: 'forced' })
      await vi.waitFor(() => {
        expect(ada.said).toContainEqual({ is: 'answer', n, isStored: true })
      })
    }
    const { snapshots } = await stores.history.index(lab, 'a.scm')
    // And the one from before, which nobody is known to have written.
    expect(snapshots.map(({ authors }) => authors)).toEqual(
      [...[GRACE, ADA].map((id) => [{ id, name: id }]), []])
  })

  test('are named there too if the server stops before that', async () => {
    const [ada, grace] = await openBoth()
    ada.type('by Ada')
    await toldStored(ada)
    ada.type('by Ada too')
    await allRead('by Ada too', ada, grace)
    await stop()
    const { snapshots } = await stores.history.index(lab, 'a.scm')
    expect(await stores.history.read(lab, 'a.scm', snapshots[0].id)).toBe('by Ada too')
    // The other one is from before.
    expect(snapshots.map(({ authors }) => authors)).toEqual([[{ id: ADA, name: ADA }], []])
  })

  test('cannot pass for someone else', async () => {
    const [ada, grace] = await openBoth()
    grace.provider.setAwarenessField('user', { id: ADA, name: 'the instructor' })
    grace.provider.setAwarenessField('more', 'x')
    grace.provider.setAwarenessField('edits', 1)
    await vi.waitFor(() => {
      expect(others(ada)).toEqual({ 'user-grace Lovelace': { cursor: null, edits: 1 } })
    })
  })

  test('are not more than they are', async () => {
    const [ada, grace] = await openBoth()
    const says = async (edits: number) => {
      grace.provider.setAwarenessField('edits', edits)
      await vi.waitFor(() => { expect(others(ada)['user-grace Lovelace']?.edits).toBe(edits) })
    }
    await says(1)
    for (let client = 1; client <= 5; client++) pretend(grace, client, AT_TOP)
    // Said after it, so that has arrived too.
    await says(2)
    expect(ada.provider.awareness?.getStates().size).toBe(2)
  })

  test('stay when they come back before their last connection is seen to be gone', async () => {
    const [ada, grace] = await openBoth()
    ada.provider.setAwarenessField('edits', 1)
    await vi.waitFor(() => { expect(others(grace)['user-ada Lovelace']?.edits).toBe(1) })
    const again = await openIn(lab, 'a.scm')
    pretend(again, ada.provider.document.clientID, { ...AT_TOP, edits: 2 })
    await vi.waitFor(() => { expect(others(grace)['user-ada Lovelace']?.edits).toBe(2) })
    // Without a word, as when the network is gone.
    ada.provider.configuration.websocketProvider.disconnect()
    await vi.waitFor(() => { expect(ada.provider.isSynced).toBe(false) })
    grace.provider.setAwarenessField('edits', 1)
    await vi.waitFor(() => { expect(others(again)['user-grace Lovelace']?.edits).toBe(1) })
    expect(others(grace)['user-ada Lovelace']?.edits).toBe(2)
  })

  test('cannot move the cursor of someone else, or have them leave', async () => {
    const [ada, grace] = await openBoth()
    const alsoAda = await openIn(lab, 'a.scm')
    ada.provider.setAwarenessField('cursor', AT_TOP.cursor)
    const client = ada.provider.document.clientID
    await vi.waitFor(() => { expect(others(alsoAda)['user-ada Lovelace']).toBeDefined() })
    let edits = 0
    for (const state of [{ cursor: cursorAt(1) }, null]) {
      pretend(grace, client, state)
      // Said after it, so that has arrived too.
      grace.provider.setAwarenessField('edits', ++edits)
      await vi.waitFor(() => {
        expect(others(alsoAda)['user-grace Lovelace']?.edits).toBe(edits)
      })
      expect(others(alsoAda)['user-ada Lovelace']).toEqual(AT_TOP)
    }
  })
})

describe('what was typed on the page of someone else', () => {
  let lab: string

  beforeEach(async () => {
    lab = await makeLab()
    await stores.documents.write({ projectId: lab, name: 'a.scm' }, new TextEncoder().encode('one'))
    await stores.shares.addLink(lab, 'edit')
    const { links } = await stores.shares.sharingOf(lab)
    await stores.shares.follow(GRACE, links.edit ?? '')
  })

  /** @returns an edit of `page` that adds `text`, made elsewhere as if on `author` */
  function asIfOn(author: LivePage, page: LivePage, text: string): Uint8Array {
    const { document } = page.provider
    const copy = new Y.Doc()
    Y.applyUpdate(copy, Y.encodeStateAsUpdate(document))
    copy.clientID = author.provider.document.clientID
    textIn(copy).insert(0, text)
    return Y.encodeStateAsUpdate(copy, Y.encodeStateVector(document))
  }

  test('is not taken from anyone else once she is here, though she has typed nothing', async () => {
    const [ada, grace] = [await openIn(lab, 'a.scm'), await openIn(lab, 'a.scm', GRACE)]
    // The pages of the IDE say so once they have the text.
    ada.provider.setAwarenessField('edits', 0)
    // By this answer the server has got all that she sent before.
    ada.send({ is: 'store', n: 1, version: 'due' })
    await vi.waitFor(() => { expect(ada.said).toContainEqual({ is: 'answer', n: 1, isStored: true }) })
    await vi.waitFor(() => { expect([...grace.heardOf]).toContain(ada.provider.document.clientID) })
    vi.spyOn(console, 'error').mockReturnValue()
    sendEdit(grace, asIfOn(ada, grace, 'INTRUDER '))
    await vi.waitFor(() => { expect(grace.closed).toEqual(['refused']) })
    expect(ada.text()).toBe('one')
  })

  /** Has the server end with an edit that it could not store. */
  async function loseUnstored() {
    const id = await idOf('a.scm', lab)
    await stop()
    stores.documents.letGo(id)
    expect(await stored('a.scm', lab)).toBe('one')
  }

  // Or all that she types without a connection would be taken for what is there already.
  test('is not taken from anyone else, also while she has no connection', async () => {
    const [ada, grace] = [await openIn(lab, 'a.scm'), await openIn(lab, 'a.scm', GRACE)]
    ada.provider.setAwarenessField('edits', 0)
    ada.type('two')
    await allRead('two', grace)
    ada.provider.configuration.websocketProvider.disconnect()
    await vi.waitFor(() => { expect(ada.provider.isSynced).toBe(false) })
    ada.type('two and three')

    vi.spyOn(console, 'error').mockReturnValue()
    sendEdit(grace, asIfOn(ada, grace, 'INTRUDER '))
    await vi.waitFor(() => { expect(grace.closed).toEqual(['refused']) })
    void ada.provider.configuration.websocketProvider.connect()
    await toldStored(ada)
    expect(await stored('a.scm', lab)).toBe('two and three')
  })

  test('is not taken from anyone else after the file has moved away and back', async () => {
    const ada = await openIn(lab, 'a.scm')
    ada.provider.setAwarenessField('edits', 0)
    ada.type('two')
    await toldStored(ada)
    ada.provider.configuration.websocketProvider.disconnect()
    ada.type('two and three')
    const before = await openIn(lab, 'a.scm', GRACE)
    const files = [{ name: 'a.scm', as: 'a.scm', isMoved: true }]
    const id = await idOf('a.scm', lab)
    await stores.documents.addFiles(SCRATCH, { from: lab, files })
    await vi.waitFor(() => { expect(before.closed).toEqual([`moved:${SCRATCH}`]) })
    await stores.documents.addFiles(lab, { from: SCRATCH, files })
    expect(await idOf('a.scm', lab)).toBe(id)

    const grace = await openIn(lab, 'a.scm', GRACE)
    vi.spyOn(console, 'error').mockReturnValue()
    sendEdit(grace, asIfOn(ada, grace, 'INTRUDER '))
    await vi.waitFor(() => { expect(grace.closed).toEqual(['refused']) })
    void ada.provider.configuration.websocketProvider.connect()
    await toldStored(ada)
    expect(await stored('a.scm', lab)).toBe('two and three')
  })

  test('is taken from her other pages', async () => {
    const [ada, alsoAda] = [await openIn(lab, 'a.scm'), await openIn(lab, 'a.scm')]
    ada.type('two')
    await allRead('two', alsoAda)
    sendEdit(alsoAda, asIfOn(ada, alsoAda, 'also '))
    await vi.waitFor(async () => { expect(await stored('a.scm', lab)).toBe('also two') })
    expect(alsoAda.closed).toEqual([])
  })

  test('is brought back by anyone if the server ended before it was stored', async () => {
    const [ada, grace] = [await openIn(lab, 'a.scm'), await openIn(lab, 'a.scm', GRACE)]
    vi.spyOn(console, 'error').mockReturnValue()
    const save = vi.spyOn(stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    ada.type('two')
    await allRead('two', grace)
    ada.provider.destroy()
    await loseUnstored()
    save.mockRestore()
    await start()
    await toldStored(grace)
    expect(await stored('a.scm', lab)).toBe('two')
  })

  test('stays hers if someone else brings it back', async () => {
    const [ada, grace] = [await openIn(lab, 'a.scm'), await openIn(lab, 'a.scm', GRACE)]
    vi.spyOn(console, 'error').mockReturnValue()
    const save = vi.spyOn(stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    ada.type('two')
    await allRead('two', grace)
    ada.provider.configuration.websocketProvider.disconnect()
    ada.type('two and three')
    await loseUnstored()
    save.mockRestore()
    await start()
    await toldStored(grace)
    void ada.provider.configuration.websocketProvider.connect()
    await toldStored(ada)
    expect(ada.closed).not.toContain('refused')
    expect(await stored('a.scm', lab)).toBe('two and three')
  })

  // As a page does with what it kept in the browser, whoever typed that.
  test.each([
    ['the server ended', async () => { await loseUnstored(); await start() }],
    ['the server let go of the file', async () => {
      stores.documents.letGo(await idOf('a.scm', lab))
      // It is out of memory once it is tried again to store it.
      await new Promise((resolve) => setTimeout(resolve, 3 * RETRY_MS))
    }],
  ])('stays hers if a page that was loaded again brings it back after %s', async (_, lose) => {
    const [ada, grace] = [await openIn(lab, 'a.scm'), await openIn(lab, 'a.scm', GRACE)]
    for (const { provider } of [ada, grace]) provider.setAwarenessField('edits', 0)
    vi.spyOn(console, 'error').mockReturnValue()
    const save = vi.spyOn(stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    ada.type('two')
    await allRead('two', grace)
    ada.provider.configuration.websocketProvider.disconnect()
    ada.type('two and three')
    const kept = Y.encodeStateAsUpdate(grace.provider.document)
    grace.provider.destroy()
    await vi.waitFor(() => { expect(documents.peopleHere()).toBe(0) })
    await lose()
    save.mockRestore()

    const again = await openIn(lab, 'a.scm', GRACE)
    expect(again.text()).toBe('one')
    again.provider.setAwarenessField('edits', 0)
    sendEdit(again, kept)
    await vi.waitFor(async () => { expect(await stored('a.scm', lab)).toBe('two') })
    void ada.provider.configuration.websocketProvider.connect()
    await toldStored(ada)
    expect([...ada.closed, ...again.closed]).not.toContain('refused')
    expect(await stored('a.scm', lab)).toBe('two and three')
  })

  test('is brought back by anyone if the server let go of the file', async () => {
    const [ada, grace] = [await openIn(lab, 'a.scm'), await openIn(lab, 'a.scm', GRACE)]
    ada.type('two')
    await allRead('two', grace)
    ada.provider.destroy()
    stores.documents.letGo(grace.provider.configuration.name)
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    expect(await stored('a.scm', lab)).toBe('one')
    void grace.provider.authenticate()
    await toldStored(grace)
    expect(await stored('a.scm', lab)).toBe('two')
  })
})

describe('one person', () => {
  /** Has `count` more connections of `user` to a file on one page. */
  const connectTimes = (id: string, count: number, user = ADA) =>
    Array.from({ length: count }, () => connect(id, user))

  const allSynced = (all: LivePage[]) => vi.waitFor(() => {
    expect(all.every(({ provider }) => provider.synced)).toBe(true)
  }, { timeout: 15_000 })

  test('has the same file open only so often', async () => {
    await put('a.scm', 'one')
    const id = await idOf('a.scm')
    const pages = connectTimes(id, MAX_ALIKE)
    await allSynced(pages)
    const [more] = connectTimes(id, 1)
    await vi.waitFor(() => { expect(more.closed).toEqual(['unavailable']) })
    pages[0].type('two')
    await allRead('two', ...pages)
    expect(pages.flatMap(({ closed }) => closed)).toEqual([])
  })

  test('has only so many files open at once', async () => {
    const ids = await Promise.all(
      Array.from({ length: MAX_OPEN / 5 + 1 }, async (_, i) => {
        await put(`${i}.scm`, 'one')
        return idOf(`${i}.scm`)
      }))
    // On as many sockets as five pages have.
    const sockets = Array.from({ length: 5 }, () => connect(ids[0]))
    await allSynced(sockets)
    const on = (page: LivePage, id: string) => {
      const closed = vi.fn()
      const provider = new HocuspocusProvider({
        name: id,
        websocketProvider: page.provider.configuration.websocketProvider,
        onAuthenticationFailed: closed,
        onClose: closed,
      })
      provider.attach()
      return { provider, closed }
    }
    const most = sockets.flatMap((page) => ids.slice(1, MAX_OPEN / 5).map((id) => on(page, id)))
    await vi.waitFor(() => {
      expect(most.every(({ provider }) => provider.synced)).toBe(true)
    }, { timeout: 5000 })
    const more = on(sockets[0], ids[MAX_OPEN / 5])
    await vi.waitFor(() => { expect(more.closed).toHaveBeenCalled() })
    expect(most.filter(({ closed }) => closed.mock.calls.length > 0)).toEqual([])
    for (const { provider } of [...most, more]) provider.destroy()
  }, 15_000)

  test('is asked about once, however often they have a file open', async () => {
    const lab = await makeLab()
    await stores.documents.write({ projectId: lab, name: 'a.scm' }, new TextEncoder().encode('one'))
    const pages = await Promise.all(Array.from({ length: 5 }, () => openIn(lab, 'a.scm')))
    const asked = vi.spyOn(stores.projects, 'roleOf')
    await stores.documents.accessChanged(lab)
    expect(asked).toHaveBeenCalledOnce()
    pages[0].type('two')
    await allRead('two', ...pages)
  })

  test('is asked about after the one before, also between pages of the same one', async () => {
    const lab = await makeLab()
    await stores.documents.write({ projectId: lab, name: 'a.scm' }, new TextEncoder().encode('one'))
    await stores.shares.addLink(lab, 'edit')
    const { links } = await stores.shares.sharingOf(lab)
    const others = [GRACE, 'user-hart', 'user-ben']
    for (const user of others) {
      await stores.shares.follow(user, links.edit ?? '')
      await openIn(lab, 'a.scm', user)
      await openIn(lab, 'a.scm')
    }
    let [asking, most] = [0, 0]
    vi.spyOn(stores.projects, 'roleOf').mockImplementation(async () => {
      most = Math.max(most, ++asking)
      await new Promise((resolve) => setTimeout(resolve, 5))
      asking--
      return 'edit'
    })
    await stores.documents.accessChanged(lab)
    expect(most).toBe(1)
  })

  test('has only a few files loaded at once, and all of them in the end', async () => {
    const ids = await Promise.all(Array.from({ length: 12 }, async (_, i) => {
      await put(`${i}.scm`, 'one')
      return idOf(`${i}.scm`)
    }))
    const load = stores.documents.load.bind(stores.documents)
    let [loading, most] = [0, 0]
    vi.spyOn(stores.documents, 'load').mockImplementation(async (...asked) => {
      most = Math.max(most, ++loading)
      await new Promise((resolve) => setTimeout(resolve, 20))
      await load(...asked)
      loading--
    })
    const pages = ids.map((id) => connect(id))
    await allSynced(pages)
    // Each could be as large as any may be, for all that is known by then.
    expect(most).toBeGreaterThan(1)
    expect(most).toBeLessThan(6)
    expect(pages.flatMap(({ closed }) => closed)).toEqual([])
  })

  test('has only so much open at once, as long as the files are large', async () => {
    // Or these would wait for some seconds in the end.
    vi.spyOn(FairShare.prototype, 'waitFor').mockReturnValue(0)
    // Typed backwards, so that Yjs has a part for each character.
    const large = new Y.Doc()
    const count = MAX_PARTS_OPEN * 0.3
    large.transact(() => {
      for (let i = 0; i < count; i++) textIn(large).insert(0, 'x')
    })
    const edit = Y.encodeStateAsUpdate(large)
    const ids = ['0.scm', '1.scm', '2.scm', '3.scm']
    for (const id of ids) {
      await put(id, 'x'.repeat(count))
      await stores.documentStore.create(SCRATCH, id, id, edit)
    }
    await put('small.scm', '')
    const small = await open('small.scm')
    const pages = ids.slice(0, 3).map((id) => connect(id))
    await allSynced(pages)
    const more = connect(ids[3])
    await vi.waitFor(() => { expect(more.closed).toEqual(['unavailable']) }, { timeout: 15_000 })
    more.provider.destroy()

    // Nor does one become as large, but nothing is lost of it.
    sendEdit(small, edit)
    await vi.waitFor(() => { expect(small.closed).toEqual(['unavailable']) }, { timeout: 15_000 })
    await vi.waitFor(async () => { expect((await stored('small.scm'))?.length).toBe(count) })
    expect(pages.flatMap(({ closed }) => closed)).toEqual([])
    pages[0].provider.destroy()
    await vi.waitFor(() => {
      expect(stores.documents.statusOf(ids[0])).toBeUndefined()
    }, { timeout: 15_000 })
    void small.provider.authenticate()
    await vi.waitFor(() => { expect(small.provider.synced).toBe(true) }, { timeout: 15_000 })
  }, 60_000)
})

describe('what a page asks for', () => {
  test('is work that is counted for whoever has it open', async () => {
    const text = 'x'.repeat(250_000)
    await put('a.scm', text)
    const spend = vi.spyOn(FairShare.prototype, 'spend')
    const spent = () => spend.mock.calls.filter(([id]) => id === ADA).map(([, ms]) => ms)
    const page = await open('a.scm')
    const work = () => workOn(page.provider.document)
    await toldStored(page)
    expect(spent()).toContain(work().toLoad)
    // Nothing is new yet.
    expect(spent()).not.toContain(work().toStore)

    // An edit, and the store that it makes necessary.
    spend.mockClear()
    page.type(`${text}y`)
    await vi.waitFor(() => { expect(spent()).toHaveLength(2) })
    expect(spent()[0]).toBe(work().toStore)
    expect(spent()[1]).toBeGreaterThan(0)
    // Another, which is stored together with that.
    page.type(`${text}yz`)
    await vi.waitFor(() => { expect(spent()).toHaveLength(3) })
  })

  test('is more work the more pages have it open, which are told of it', async () => {
    await put('a.scm', '')
    const page = await open('a.scm')
    await toldStored(page)
    const spend = vi.spyOn(FairShare.prototype, 'spend')
    vi.spyOn(Document.prototype, 'getConnectionsCount').mockReturnValue(100_000)
    page.provider.setAwarenessField('edits', 1)
    await vi.waitFor(() => { expect(spend).toHaveBeenCalled() })
    expect(spend.mock.lastCall?.[1]).toBeGreaterThan(500)
  })

  test('counts as the most it can be only until that is known', async () => {
    await put('a.scm', 'one')
    const id = await idOf('a.scm')
    const spend = vi.spyOn(FairShare.prototype, 'spend')
    const sum = () => spend.mock.calls.reduce((all, [, ms]) => all + ms, 0)
    const [page, refused] = [connect(id), connect(id, ADA, 'other')]
    await vi.waitFor(() => { expect(page.provider.synced).toBe(true) })
    await vi.waitFor(() => { expect(refused.closed).toHaveLength(1) })
    await toldStored(page)
    expect(Math.max(...spend.mock.calls.map(([, ms]) => ms))).toBeGreaterThan(MAX_TO_LOAD)
    expect(sum()).toBeGreaterThan(1)
    expect(sum()).toBeLessThan(100)
  })

  test('counts as that no longer if the page goes away, or nobody can load the file', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const id = await idOf('a.scm')
    const spend = vi.spyOn(FairShare.prototype, 'spend')
    const sum = () => spend.mock.calls.reduce((all, [, ms]) => all + ms, 0)
    let fail: () => void = () => undefined
    const loading = vi.spyOn(stores.documents, 'load').mockImplementation(() =>
      new Promise((_, reject) => { fail = () => { reject(new Error('away')) } }))
    const [gone, ...others] = [connect(id), connect(id), connect(id)]
    await vi.waitFor(() => { expect(spend).toHaveBeenCalledTimes(3) })
    await vi.waitFor(() => { expect(loading).toHaveBeenCalled() })
    gone.provider.configuration.websocketProvider.destroy()
    await new Promise((resolve) => setTimeout(resolve, 50))
    // Or someone could have any number of files loaded by coming and going.
    expect(sum()).toBeGreaterThan(3 * MAX_TO_LOAD)
    fail()
    await vi.waitFor(() => { expect(others.map(({ closed }) => closed.length)).toEqual([1, 1]) })
    await vi.waitFor(() => { expect(sum()).toBeLessThan(10) })
    expect(sum()).toBeGreaterThan(0)
  })

  // It would be among the people who have the file open until the server ends.
  test.each(['page goes away', 'session ends'])(
    'is not kept if the %s while the file is loading', async (what) => {
      await put('a.scm', 'one')
      const id = await idOf('a.scm')
      const load = stores.documents.load.bind(stores.documents)
      let goOn: () => void = () => undefined
      const mayGoOn = new Promise<void>((resolve) => { goOn = resolve })
      const loading = vi.spyOn(stores.documents, 'load').mockImplementation(async (...asked) => {
        await mayGoOn
        await load(...asked)
      })
      const page = connect(id)
      await vi.waitFor(() => { expect(loading).toHaveBeenCalled() })
      const closed = vi.fn()
      page.provider.configuration.websocketProvider.webSocket?.addEventListener('close', closed)
      if (what === 'session ends') {
        isSignedOut = true
        await live.checkPagesOf(ADA)
      } else {
        page.provider.destroy()
      }
      await vi.waitFor(() => { expect(closed).toHaveBeenCalled() })
      page.provider.destroy()
      // Which the server is told of a little later.
      await new Promise((resolve) => setTimeout(resolve, 50))
      goOn()
      await loading.mock.results[0].value
      await vi.waitFor(() => { expect(stores.documents.statusOf(id)).toBeUndefined() })
      expect(documents.peopleHere()).toBe(0)
    })

  test('is all done before it is taken for closed', async () => {
    await put('a.scm', '')
    const page = await open('a.scm')
    for (let n = 1; n <= 30; n++) page.type('x'.repeat(n))
    page.provider.destroy()
    await vi.waitFor(() => { expect(documents.peopleHere()).toBe(0) })
    await vi.waitFor(async () => { expect(await stored('a.scm')).toBe('x'.repeat(30)) })
  })
})

describe('a page whose session has ended', () => {
  // As a program can that does not close when it is told to.
  test('has nothing more taken from it, though it stays', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    const { webSocket } = page.provider.configuration.websocketProvider
    const socket = webSocket as unknown as WebSocket
    socket.pause()
    isSignedOut = true
    await live.checkPagesOf(ADA)
    page.type('two')
    socket.resume()
    await once(socket, 'close')
    await vi.waitFor(() => { expect(documents.peopleHere()).toBe(0) })
    expect(await stored('a.scm')).toBe('one')
  })
})

/** Has a page send `update`, whatever it has itself. */
function sendEdit({ provider: { document } }: LivePage, update: Uint8Array) {
  document.transact((transaction) => {
    document.emit('update', [update, null, document, transaction])
  })
}

// Each would stay in the document for good. The editor knows only text.
describe('a page that sends what is not text', () => {
  const edits: [string, (document: Y.Doc) => void][] = [
    ['a line break of Windows', (document) => { textIn(document).insert(0, 'a\r\nb') }],
    ['formatting', (document) => { textIn(document).format(0, 1, { bold: true }) }],
    ['a picture', (document) => { textIn(document).insertEmbed(0, { image: 'x' }) }],
    ['an attribute', (document) => { textIn(document).setAttribute('a', 1) }],
    ['something beside the text', (document) => { document.getMap('m').set('a', 1) }],
    ['a second text', (document) => { document.getText('other').insert(0, 'a') }],
    ['a list beside the text', (document) => { document.getArray('l').push(['a']) }],
    ['too much', (document) => {
      textIn(document).insert(0, 'x'.repeat(MAX_LENGTH))
    }],
  ]

  test.each(edits)('has the file closed: %s', async (_, edit) => {
    await put('a.scm', 'one')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    edit(here.provider.document)
    await vi.waitFor(() => { expect(here.closed).toEqual(['refused']) })
    here.provider.destroy()

    there.type('one, two')
    await toldStored(there)
    expect(await stored('a.scm')).toBe('one, two')
    expect([...there.provider.document.share.keys()]).toEqual([TEXT_NAME])
  })

  // Yjs would keep each, and merge all of them again with every other edit.
  test('cannot pile up edits to what is not there', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    const id = await idOf('a.scm')
    for (let i = 0; i < 3; i++) {
      const other = new Y.Doc()
      textIn(other).insert(0, 'missing')
      const before = Y.encodeStateVector(other)
      textIn(other).insert(7, 'x'.repeat(100_000))
      // Deletions are kept apart from the rest.
      for (let at = 7; at < 1007; at++) textIn(other).delete(at, 1)
      sendEdit(page, Y.encodeStateAsUpdate(other, before))
    }
    page.type('one, two')
    await vi.waitFor(async () => { expect(await stored('a.scm')).toBe('one, two') })
    const document = await stores.documentStore.read(id)
    expect(document?.state.length).toBeLessThan(1000)
    expect(page.closed).toEqual([])
  })

  test('may delete and type at once, near the limit', async () => {
    await put('a.txt', 'one')
    const page = await open('a.txt')
    page.type('x'.repeat(MAX_LENGTH - 1))
    await toldStored(page)
    page.provider.document.transact(() => {
      const text = textIn(page.provider.document)
      text.delete(0, 10)
      text.insert(0, 'y'.repeat(10))
    })
    await toldStored(page)
    expect(page.closed).toEqual([])
  })

  // It would take minutes, during which the server does nothing else (#978).
  test('cannot keep the server busy, and the others go on', async () => {
    const logged = vi.spyOn(console, 'error').mockReturnValue()
    const count = 20_000
    await put('a.txt', 'x'.repeat(count + 1))
    const [here, there] = [await open('a.txt'), await open('a.txt')]
    const start = performance.now()
    const [typist] = here.provider.document.store.clients.keys()
    sendEdit(here, farApart(typist, count))
    await vi.waitFor(() => { expect(there.closed).toEqual(['replaced']) }, { timeout: 10_000 })
    expect(performance.now() - start).toBeLessThan(10_000)
    expect(here.closed).toEqual(['refused'])
    expect(logged).toHaveBeenCalledWith(expect.stringContaining('Could not apply'), expect.anything())
    expect(there.text()).toBe('x'.repeat(count + 1))

    const again = await open('a.txt')
    again.type('two')
    await toldStored(again)
    expect(await stored('a.txt')).toBe('two')
  })

  test('has each edit applied only once', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    const looked = vi.spyOn(Y.Item.prototype, 'getMissing')
    sendEdit(page, madeEdit([[1, 0, [{ is: 'text', text: 'a' }]]]))
    await vi.waitFor(async () => { expect(await stored('a.scm')).toContain('a') })
    const atServer = looked.mock.calls.filter(([{ doc }]) => doc !== page.provider.document)
    expect(atServer).toHaveLength(1)
  })

  test('has the file closed if there is no room for more', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    vi.spyOn(stores.documents, 'hasRoomFor').mockReturnValue(false)
    page.type('two')
    await vi.waitFor(() => { expect(page.closed).toEqual(['refused']) })
    expect(await stored('a.scm')).toBe('one')
  })

  test('has the file closed also if that is what Yjs cannot apply', async () => {
    await put('a.scm', 'one')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    sendEdit(here, madeEdit([[1, 0, [{ is: 'text', text: '' }]]]))
    await vi.waitFor(() => { expect(here.closed).toEqual(['refused']) })
    there.type('two')
    await toldStored(there)
    expect((await open('a.scm')).text()).toBe('two')
  })

  /** @returns a socket of Ada's that has nothing open yet, and why it is closed */
  async function socketOf() {
    const socket = new WebSocket(`ws://127.0.0.1:${port}${LIVE_PATH}`, {
      origin: ORIGIN, headers: { cookie: ADA },
    })
    const isClosed = vi.fn()
    socket.on('close', isClosed)
    await once(socket, 'open')
    return { socket, isClosed }
  }

  /** @returns a message about the document `name`, with `length` bytes in it */
  function messageAbout(name: string, length: number): Uint8Array {
    const encoder = encoding.createEncoder()
    encoding.writeVarString(encoder, name)
    encoding.writeVarUint(encoder, 0)
    encoding.writeVarUint8Array(encoder, new Uint8Array(length))
    return encoding.toUint8Array(encoder)
  }

  test('has its socket closed if the name of the file is long that it asks for', async () => {
    const [good, long] = [await socketOf(), await socketOf()]
    good.socket.send(messageAbout(`${'a'.repeat(100)}\0${'b'.repeat(50)}`, 1))
    long.socket.send(messageAbout(`a\0${'b'.repeat(500)}`, 1))
    await vi.waitFor(() => { expect(long.isClosed).toHaveBeenCalled() })
    expect(good.isClosed).not.toHaveBeenCalled()
    good.socket.close()
  })

  // Hocuspocus keeps some of it, such as the version of the page, for as long as a file is open.
  test('has its socket closed if anything is long that is not an edit', async () => {
    const ask = (version: string) => {
      const encoder = encoding.createEncoder()
      encoding.writeVarString(encoder, 'a')
      for (const kind of [2, 0]) encoding.writeVarUint(encoder, kind)
      for (const text of ['', version]) encoding.writeVarString(encoder, text)
      return encoding.toUint8Array(encoder)
    }
    const [good, long] = [await socketOf(), await socketOf()]
    good.socket.send(ask('a'.repeat(1000)))
    long.socket.send(ask('a'.repeat(20_000)))
    await vi.waitFor(() => { expect(long.isClosed).toHaveBeenCalled() })
    expect(good.isClosed).not.toHaveBeenCalled()
    good.socket.close()
  })

  test('has its socket closed if it sends much about a file that it has not opened', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    const { socket, isClosed } = await socketOf()
    socket.send(messageAbout('a', 600_000))
    await new Promise((resolve) => setTimeout(resolve, 100))
    expect(isClosed).not.toHaveBeenCalled()
    socket.send(messageAbout('b', 600_000))
    await vi.waitFor(() => { expect(isClosed).toHaveBeenCalled() })
  })

  test('nonsense closes at most its own socket', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const page = await open('a.scm')
    const id = await idOf('a.scm')
    for (const bytes of [[], [0], [255, 255, 255], [id.length, ...Buffer.from(id), 0, 2, 200]]) {
      const socket = new WebSocket(`ws://127.0.0.1:${port}${LIVE_PATH}`, {
        origin: ORIGIN, headers: { cookie: ADA },
      })
      await once(socket, 'open')
      socket.send(new Uint8Array(bytes))
      socket.close()
      await once(socket, 'close')
    }
    page.type('two')
    await toldStored(page)
  })
})

describe('while the database is away', () => {
  test('the edits stay, are passed on, and are stored later', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    const saving = vi.spyOn(stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    here.type('two')
    await vi.waitFor(() => { expect(there.said.at(-1)).toEqual({ is: 'unstored' }) },
      { timeout: 5000 })
    expect(there.text()).toBe('two')
    expect(await stored('a.scm')).toBe('one')

    saving.mockRestore()
    // Nobody types anything more.
    await toldStored(there)
    expect(await stored('a.scm')).toBe('two')
  })

  test.each([
    ['at once', true, 0],
    ['after the next store was due', false, 700],
  ])('the version of a page that has left is added later, if it fails %s', async (_, isStored, ms) => {
    vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const page = await open('a.scm')
    page.type('two')
    await toldStored(page)
    const text = async () =>
      new TextDecoder().decode(await stores.documents.read(file('a.scm')))
    const newest = async () => {
      const { snapshots: [{ id }] } = await stores.history.index(SCRATCH, 'a.scm')
      return stores.history.read(SCRATCH, 'a.scm', id)
    }
    page.type('three')
    await vi.waitFor(async () => { expect(await text()).toBe('three') })
    if (isStored) await toldStored(page)
    await leaveWhileItHangs(page, ms)
    await vi.waitFor(async () => { expect(await newest()).toBe('three') })
  })

  test('a file that is still open is only stored later, without a version', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const page = await open('a.scm')
    const leave = vi.spyOn(stores.documents, 'leave')
    vi.spyOn(stores.documentStore, 'save').mockRejectedValueOnce(new Error('away'))
    page.type('two')
    await vi.waitFor(async () => { expect(await stored('a.scm')).toBe('two') })
    expect(leave).not.toHaveBeenCalled()
  })

  test('the edits of a page that has left are stored later', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const page = await open('a.scm')
    const saving = vi.spyOn(stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    page.type('two')
    await vi.waitFor(() => { expect(page.said.at(-1)).toEqual({ is: 'unstored' }) },
      { timeout: 5000 })
    page.provider.destroy()
    await new Promise((resolve) => setTimeout(resolve, 3 * RETRY_MS))

    saving.mockRestore()
    await vi.waitFor(async () => { expect(await stored('a.scm')).toBe('two') })
    // And then it is let go of.
    const id = await idOf('a.scm')
    await vi.waitFor(() => { expect(stores.documents.statusOf(id)).toBeUndefined() })
  })
})

test('a file is stored and let go of once nobody has it open', async () => {
  await put('a.scm', 'one')
  const page = await open('a.scm')
  const id = await idOf('a.scm')
  page.type('two')
  await vi.waitFor(() => { expect(page.provider.hasUnsyncedChanges).toBe(false) })
  page.provider.destroy()
  await vi.waitFor(() => { expect(stores.documents.statusOf(id)).toBeUndefined() })
  expect(await stored('a.scm')).toBe('two')
})

describe('a server that stops', () => {
  test('stores what it has, and the next one takes the rest', async () => {
    await put('a.scm', '1\n2\n')
    const [here, there] = [await open('a.scm'), await open('a.scm')]
    here.type('1 here\n2\n')
    await allRead('1 here\n2\n', there)
    await stop()
    expect(await stored('a.scm')).toBe('1 here\n2\n')

    // Typed while there is no server.
    here.type('1 here again\n2\n')
    there.type('1 here\n2 there\n')
    await start()
    await allRead('1 here again\n2 there\n', here, there)
    await Promise.all([toldStored(here), toldStored(there)])
    expect(await stored('a.scm')).toBe('1 here again\n2 there\n')
  })

  test('gets what is typed just as a page comes back, and what was typed before', async () => {
    await put('a.scm', '1\n2\n')
    const page = await open('a.scm')
    await stop()
    page.type('1\n2 without a server\n')
    // Sent before the two have compared what they have.
    page.provider.on('open', () => { page.type('1 again\n2 without a server\n') })
    await start()
    await toldStored(page)
    expect(await stored('a.scm')).toBe('1 again\n2 without a server\n')
  })

  test('says so if it could not', async () => {
    const logged = vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const page = await open('a.scm')
    page.type('two')
    await vi.waitFor(() => { expect(page.provider.hasUnsyncedChanges).toBe(false) })
    vi.spyOn(stores.documentStore, 'save').mockRejectedValue(new Error('away'))
    await stop()
    expect(logged.mock.calls.flat()).toContain('Stopped without storing a document:')
    vi.restoreAllMocks()
    await start()
    // The page still has it.
    await toldStored(page)
    expect(await stored('a.scm')).toBe('two')
  })
})

describe('a page that shows a project', () => {
  let lab: string
  const moved = { from: SCRATCH, files: [{ name: 'labs/a.scm', as: 'a.scm', isMoved: true }] }

  beforeEach(async () => {
    lab = await makeLab()
  })

  test('edits the files in it', async () => {
    await stores.documents.write(
      { projectId: lab, name: 'a.scm' }, new TextEncoder().encode('one'))
    const page = await openIn(lab, 'a.scm')
    page.type('two')
    await toldStored(page)
    expect(new TextDecoder().decode(await stores.files.read(lab, 'a.scm'))).toBe('two')
  })

  test('gives what was just typed to a student who starts from it', async () => {
    await stores.documents.write(
      { projectId: lab, name: 'a.scm' }, new TextEncoder().encode('one'))
    stores.projects.instructors.add(ADA)
    const made = await stores.labs.create(ADA, 'Lab 3', lab)
    const page = await openIn(lab, 'a.scm')
    const other = await openIn(lab, 'a.scm')
    page.type('two')
    await allRead('two', other)
    const { id } = await stores.labs.start(GRACE, made?.link ?? '') ?? { id: '' }
    expect(await stored('a.scm', id)).toBe('two')
  })

  test('has a file taken from it that moves into another, and can open it there', async () => {
    await put('labs/a.scm', 'one')
    const page = await open('labs/a.scm')
    await stores.documents.addFiles(lab, moved)
    await vi.waitFor(() => { expect(page.closed).toEqual([`moved:${lab}`]) })
    expect((await openIn(lab, 'a.scm')).text()).toBe('one')
  })

  test('has it taken away even if it moves while the page is on its way in', async () => {
    await put('labs/a.scm', 'one')
    const id = await idOf('labs/a.scm')
    await stores.documents.addFiles(lab, moved)
    // As it was when the page asked.
    vi.spyOn(stores.documents, 'projectOf').mockResolvedValueOnce(SCRATCH)
    const page = connect(id, ADA, SCRATCH)
    await vi.waitFor(() => { expect(page.closed).toEqual([`moved:${lab}`]) })
  })

  test('has to ask again if the file is let go of while the page is on its way in', async () => {
    await put('a.scm', 'one')
    const here = await open('a.scm')
    const id = await idOf('a.scm')
    // Until then there is a document to come in to, which is no longer the file's.
    let letGo: () => void = () => undefined
    vi.spyOn(stores.documents, 'leave')
      .mockReturnValueOnce(new Promise((resolve) => { letGo = resolve }))
    vi.spyOn(stores.files, 'rename').mockRejectedValueOnce(new Error('lost'))
    await expect(stores.documents.rename(file('a.scm'), 'b.scm')).rejects.toThrow('lost')
    const page = connect(id)
    await vi.waitFor(() => {
      expect([here.closed, page.closed]).toEqual([['replaced'], ['replaced']])
    })
    letGo()
    void page.provider.authenticate()
    await allRead('one', page)
    page.type('two')
    await toldStored(page)
    expect(await stored('a.scm')).toBe('two')
  })

  test('is told of the files that others make in it', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    await put('b.scm', 'one')
    await vi.waitFor(() => { expect(page.said).toContainEqual({ is: 'project-changed' }) })
  })
})
