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

import type { Access } from '../../src/live/sharing'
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
    documents: createLiveDocuments(stores.documents, stores.shares, RETRY_MS),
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
  await start()
})

afterEach(async () => {
  for (const { provider } of pages) provider.destroy()
  vi.restoreAllMocks()
  await stop()
})

const file = (name: string, owner = ADA) => ({ owner, name })

const put = (name: string, contents: string) =>
  stores.documents.write(file(name), new TextEncoder().encode(contents))

/** @returns what the storage holds, whatever is open */
async function stored(name: string): Promise<string | undefined> {
  const bytes = await stores.files.read(ADA, name)
  return bytes && new TextDecoder().decode(bytes)
}

async function idOf(name: string): Promise<string> {
  const opened = await stores.documents.open(file(name))
  if (typeof opened !== 'object') throw new Error(`Did not open: ${String(opened)}`)
  return opened.docId
}

/** Asks for a document as a page of `user`, without waiting for it. */
function connect(id: string, user = ADA): LivePage {
  const page = connectPage(id, port, { origin: ORIGIN, headers: { cookie: user } })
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
    const { snapshots } = await stores.history.index(ADA, 'a.scm')
    expect(await stores.history.read(ADA, 'a.scm', snapshots[0].id)).toBe('two')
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
    expect((await stores.history.index(ADA, 'a.scm')).snapshots).toHaveLength(1)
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
  async function refusal(id: string, user = ADA): Promise<string> {
    const page = connect(id, user)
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

  test('while the database is away, and does later', async () => {
    const logged = vi.spyOn(console, 'error').mockReturnValue()
    await put('a.scm', 'one')
    const id = await idOf('a.scm')
    for (const method of ['ownerOf', 'read'] as const) {
      vi.spyOn(stores.documentStore, method).mockRejectedValueOnce(new Error('away'))
      expect(await refusal(id)).toBe('unavailable')
    }
    vi.spyOn(stores.shareStore, 'accessTo').mockRejectedValueOnce(new Error('away'))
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

describe('a file that is shared', () => {
  beforeEach(async () => { await put('a.scm', 'one') })

  /** Lets `user` into the file, as one of its links does. */
  async function share(access: Access, user = GRACE) {
    await stores.shares.addLink(file('a.scm'), access)
    const sharing = await stores.shares.sharingOf(file('a.scm'))
    await stores.shares.follow(user, sharing?.links[access] ?? '')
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
    const bytes = await stores.documents.read(file('a.scm'))
    expect(new TextDecoder().decode(bytes)).toBe('one')
  }

  test('is edited by both', async () => {
    await share('edit')
    const [ada, grace] = [await open('a.scm'), await open('a.scm', GRACE)]
    grace.type('one, two')
    await allRead('one, two', ada)
    ada.type('zero, one, two')
    await allRead('zero, one, two', grace)
    await Promise.all([toldStored(ada), toldStored(grace)])
    expect(await stored('a.scm')).toBe('zero, one, two')
  })

  test('is only seen by whoever may only view it', async () => {
    await share('view')
    const [ada, grace] = [await open('a.scm'), await open('a.scm', GRACE)]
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
    expect([ada.text(), await stored('a.scm')]).toEqual(['two, three', 'two, three'])
    expect(grace.closed).toEqual([])
  })

  test('gets no version from whoever may only view it', async () => {
    await share('view')
    const [ada, grace] = [await open('a.scm'), await open('a.scm', GRACE)]
    ada.type('two')
    await toldStored(ada)
    ada.type('three')
    await allRead('three', grace)
    grace.send({ is: 'store', n: 1, version: 'forced' })
    await answered(grace)
    expect((await stores.history.index(ADA, 'a.scm')).snapshots).toHaveLength(1)
  })

  test('is closed for whoever is removed, and for nobody else', async () => {
    const ALAN = 'user-alan'
    await share('edit')
    await share('edit', ALAN)
    const id = await idOf('a.scm')
    const [ada, grace, alan] = [
      await open('a.scm'), await open('a.scm', GRACE), await open('a.scm', ALAN)]
    grace.type('one, by Grace')
    await allRead('one, by Grace', ada, alan)

    await stores.shares.remove(file('a.scm'), GRACE)
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    grace.type('one, by Grace again')
    alan.type('one, by Alan')
    await allRead('one, by Alan', ada)
    await toldStored(alan)
    expect([ada.closed, alan.closed]).toEqual([[], []])
    const again = connect(id, GRACE)
    await vi.waitFor(() => { expect(again.closed).toEqual(['replaced']) })
    expect(again.text()).toBe('')
  })

  test('is closed for whoever leaves, and for everyone when it no longer is', async () => {
    await share('edit')
    const grace = await open('a.scm', GRACE)
    const [{ id }] = await stores.shares.sharedWith(GRACE)
    await stores.shares.leave(GRACE, id)
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })

    await share('view')
    const [ada, again] = [await open('a.scm'), await open('a.scm', GRACE)]
    await stores.shares.remove(file('a.scm'))
    await vi.waitFor(() => { expect(again.closed).toEqual(['replaced']) })
    expect(ada.closed).toEqual([])
  })

  test('is opened again by whoever may edit it from now on', async () => {
    await share('view')
    const grace = await open('a.scm', GRACE)
    await share('edit')
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    const again = await open('a.scm', GRACE)
    again.type('two')
    await toldStored(again)
    expect(await stored('a.scm')).toBe('two')
    // Nothing more to be had from the other link.
    await share('view')
    expect(again.closed).toEqual([])
  })

  test('is not shown to whoever is removed while it loads', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await share('edit')
    const id = await idOf('a.scm')
    const found = await stores.documentStore.read(id)
    vi.spyOn(stores.documentStore, 'read').mockImplementationOnce(async () => {
      await stores.shares.remove(file('a.scm'), GRACE)
      return found
    })
    // Which they do before they have anything.
    const grace = typeEarly(connect(id, GRACE))
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    await toldNothing(grace)
  })

  test('is not shown to whoever is removed just as they come in', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await share('edit')
    const ada = await open('a.scm')
    vi.spyOn(stores.shareStore, 'accessTo').mockImplementationOnce(async () => {
      await stores.shares.remove(file('a.scm'), GRACE)
      return 'edit'
    })
    const grace = typeEarly(connect(await idOf('a.scm'), GRACE))
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    await toldNothing(grace)
    ada.type('two')
    await toldStored(ada)
    expect(await stored('a.scm')).toBe('two')
  })

  test('takes no edit that arrives while someone is being removed', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await share('edit')
    const [ada, grace] = [await open('a.scm'), await open('a.scm', GRACE)]
    vi.spyOn(stores.shareStore, 'accessTo').mockImplementation(async (userId) => {
      if (userId !== GRACE) return 'edit'
      // Long enough for the edit to arrive before she is sent away.
      await new Promise((resolve) => setTimeout(resolve, 200))
      return undefined
    })
    const removing = stores.shares.remove(file('a.scm'), GRACE)
    await new Promise((resolve) => setTimeout(resolve, 50))
    grace.type('INTRUDER')
    await removing
    await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    expect(ada.text()).toBe('one')
    ada.type('one, two')
    await toldStored(ada)
    expect(await stored('a.scm')).toBe('one, two')
  })

  test('is closed for whoever is removed, also if the answer of the database is lost',
    async () => {
      await share('edit')
      const grace = await open('a.scm', GRACE)
      const { shareStore } = stores
      const remove = shareStore.remove.bind(shareStore)
      vi.spyOn(shareStore, 'remove').mockImplementationOnce(async (...args) => {
        await remove(...args)
        throw new Error('lost')
      })
      await expect(stores.shares.remove(file('a.scm'), GRACE)).rejects.toThrow('lost')
      await vi.waitFor(() => { expect(grace.closed).toEqual(['replaced']) })
    })

  test('is closed until it can be told who may open it, and then comes back', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    await share('edit')
    const [ada, grace] = [await open('a.scm'), await open('a.scm', GRACE)]
    const asking = vi.spyOn(stores.shareStore, 'accessTo').mockRejectedValue(new Error('away'))
    await stores.shares.remove(file('a.scm'), GRACE)
    await vi.waitFor(() => {
      expect([ada.closed, grace.closed]).toEqual([['unavailable'], ['unavailable']])
    })
    ada.type('two')

    asking.mockRestore()
    for (const { provider } of [ada, grace]) void provider.authenticate()
    await toldStored(ada)
    expect(await stored('a.scm')).toBe('two')
    expect(grace.closed).toEqual(['unavailable', 'replaced'])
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
