// @vitest-environment node

// Files edited over the live channel, by pages that each have a socket and the client
// that the IDE will have. Who may have a socket at all is live.test.ts's business, and
// what becomes of a file documents.test.ts's.

import { once } from 'node:events'
import { createServer, type Server } from 'node:http'
import type { AddressInfo } from 'node:net'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { WebSocket } from 'ws'
import * as Y from 'yjs'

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

/** Starts a server with the files there are, at the same address as the last. */
async function start() {
  server = createServer(LIVE_SERVER_OPTIONS).listen(port, '127.0.0.1')
  live = createLiveChannel(server, {
    isTrusted: ({ origin }) => Promise.resolve(origin === ORIGIN),
    userOf: ({ cookie = '' }) => Promise.resolve({ id: cookie }),
    documents: createLiveDocuments(stores, RETRY_MS),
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
async function stored(name: string): Promise<string | undefined> {
  const bytes = await stores.files.read(SCRATCH, name)
  return bytes && new TextDecoder().decode(bytes)
}

async function idOf(name: string): Promise<string> {
  const opened = await stores.documents.open(file(name))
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

/** Opens a file as a page of `user`. */
async function open(name: string, user = ADA): Promise<LivePage> {
  const page = connect(await idOf(name), user)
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

  /** Opens a file of the project `lab`. */
  async function openInLab(name: string): Promise<LivePage> {
    const opened = await stores.documents.open({ projectId: lab, name })
    const page = connect((opened as { docId: string }).docId, ADA, lab)
    await vi.waitFor(() => { expect(page.provider.synced).toBe(true) })
    return page
  }

  beforeEach(async () => {
    lab = await makeLab()
  })

  test('edits the files in it', async () => {
    await stores.documents.write(
      { projectId: lab, name: 'a.scm' }, new TextEncoder().encode('one'))
    const page = await openInLab('a.scm')
    page.type('two')
    await toldStored(page)
    expect(new TextDecoder().decode(await stores.files.read(lab, 'a.scm'))).toBe('two')
  })

  test('has a file taken from it that moves into another, and can open it there', async () => {
    await put('labs/a.scm', 'one')
    const page = await open('labs/a.scm')
    await stores.documents.addFiles(lab, moved)
    await vi.waitFor(() => { expect(page.closed).toEqual([`moved:${lab}`]) })
    expect((await openInLab('a.scm')).text()).toBe('one')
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

  test('is told of the files that others make in it', async () => {
    await put('a.scm', 'one')
    const page = await open('a.scm')
    await put('b.scm', 'one')
    await vi.waitFor(() => { expect(page.said).toContainEqual({ is: 'files-changed' }) })
  })
})
