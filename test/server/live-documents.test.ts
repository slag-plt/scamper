// @vitest-environment node

// Files edited over the live channel, by pages that each have a socket and the client
// that the IDE will have. Who may have a socket at all is live.test.ts's business, and
// what becomes of a file documents.test.ts's.

import { once } from 'node:events'
import { createServer, type Server } from 'node:http'
import type { AddressInfo } from 'node:net'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { WebSocket } from 'ws'
import { applyAwarenessUpdate, Awareness, encodeAwarenessUpdate } from 'y-protocols/awareness'
import * as Y from 'yjs'

import type { Access } from '../../src/fs/projects'
import type { Presence } from '../../src/live/person'
import { TEXT_NAME, textIn } from '../../src/live/text'
import { MAX_LENGTH } from '../../server/src/documents'
import {
  createLiveChannel,
  LIVE_PATH,
  LIVE_SERVER_OPTIONS,
  type LiveChannel,
} from '../../server/src/live'
import { createLiveDocuments } from '../../server/src/live-documents'
import { memoryStores } from '../../server/src/store'
import { connectPage, toldStored, type LivePage } from './live-page'
import { ORIGIN } from './memory-auth'

const ADA = 'user-ada'
const GRACE = 'user-grace'
const RETRY_MS = 50

/** Ada's project, which has the files. */
const SCRATCH = await memoryStores().projects.scratchOf(ADA)

let stores: ReturnType<typeof memoryStores>
let server: Server
let live: LiveChannel
let port = 0
let pages: LivePage[]

/**
 * Starts a server with the files there are, at the same address as the last.
 * @param beatMs how often it checks the pages, or undefined for hardly ever
 */
async function start(beatMs?: number) {
  server = createServer(LIVE_SERVER_OPTIONS).listen(port, '127.0.0.1')
  live = createLiveChannel(server, {
    isTrusted: ({ origin }) => Promise.resolve(origin === ORIGIN),
    userOf: ({ cookie = '' }) => Promise.resolve({ id: cookie, name: `${cookie} Lovelace` }),
    documents: createLiveDocuments(stores, RETRY_MS),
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
  stores = memoryStores(true)
  // As every request for a file does.
  await stores.projects.scratchOf(ADA)
  await start()
})

afterEach(async () => {
  for (const { provider } of pages) provider.destroy()
  vi.restoreAllMocks()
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
 * @param project that the page shows, or undefined for one that does not say
 */
function connect(id: string, user = ADA, project?: string): LivePage {
  const query = project === undefined ? '' : `?project=${project}`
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
  async function refusal(id: string, user = ADA, project?: string): Promise<string> {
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

  test('where files are not edited live', async () => {
    await put('a.scm', 'one')
    const id = await idOf('a.scm')
    await stop()
    stores = memoryStores(false)
    await start()
    expect(await refusal(id)).toBe('off')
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

describe('the people who have a file open', () => {
  /** @returns what `page` knows of everyone else, by name */
  function others({ provider }: LivePage): Partial<Record<string, Presence>> {
    const { awareness } = provider
    if (awareness === null) throw new Error('It does not say who is there')
    return Object.fromEntries([...awareness.getStates() as Map<number, Presence>]
      .filter(([client]) => client !== awareness.clientID)
      .map(([, { user, ...rest }]) => [user?.name ?? '', rest]))
  }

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
    expect(snapshots.map(({ authors }) => authors)).toEqual(
      [GRACE, ADA].map((id) => [{ id, name: id }]))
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
    const byAda = [{ id: ADA, name: ADA }]
    expect(snapshots.map(({ authors }) => authors)).toEqual([byAda, byAda])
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
      // Which has the page send it.
      const { document } = page.provider
      const update = Y.encodeStateAsUpdate(other, before)
      document.transact((transaction) => {
        document.emit('update', [update, null, document, transaction])
      })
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
