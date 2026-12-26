import { beforeEach, describe, expect, test, vi } from 'vitest'
import * as Y from 'yjs'

import { API_ROOT, route, type ApiRequest } from '../../server/src/api'
import { memoryStores } from '../../server/src/store'
import { fingerprint } from '../../src/fs/fs'
import type { HistoryIndex } from '../../src/history/history'
import { editTo, textIn } from '../../src/live/text'

// Files are edited live from #902 on, but older releases stay reachable and save a
// file as a whole. What follows is what their pages send, while another page has the
// file open live.

const USER = 'user-1'

let stores: ReturnType<typeof memoryStores>
/** What the other page and the server have. */
let text: Y.Text
let docId: string
let now: number

const bytes = (contents: string) => new TextEncoder().encode(contents)

const send = (method: string, path: string, rest: Partial<ApiRequest> = {}) =>
  route({ method, path: API_ROOT + path, now: new Date(now), userId: USER, ...rest }, stores)

async function read(name = 'lab.scm') {
  return new TextDecoder().decode((await send('GET', `/fs/files/${name}`)).bytes)
}

/** Types in the live page, whose edits are stored as they are after a pause. */
async function type(contents: string) {
  editTo(text, contents)
  await stores.documents.store(docId)
}

/** @returns every version of `lab.scm`, newest first */
async function versions() {
  const { snapshots } = (await send('GET', '/history/files/lab.scm')).body as HistoryIndex
  return Promise.all(snapshots.map(async ({ id }) => {
    const { body } = await send('GET', `/history/files/lab.scm/${id}`)
    return (body as { contents: string }).contents
  }))
}

beforeEach(async () => {
  now = Date.now()
  stores = memoryStores(true)
  await send('PUT', '/fs/files/lab.scm', { body: bytes('old') })
  const opened = await send('POST', '/documents', { body: { name: 'lab.scm' } })
  docId = (opened.body as { docId: string }).docId
  const document = new Y.Doc()
  await stores.documents.load(docId, document, {
    onStored: vi.fn(), onRenamed: vi.fn(), onFilesChanged: vi.fn(), onAccessChanged: vi.fn(), onEnded: vi.fn(),
  })
  text = textIn(document)
  await type('live')
})

// 4.11.0 and older: nothing says which release it is, nor what a save replaces.
describe('a page from before the next release', () => {
  const save = (contents: string, name = 'lab.scm') =>
    send('PUT', `/fs/files/${name}`, { body: bytes(contents) })

  test('cannot save over a file, and its text goes into the history', async () => {
    expect((await save('old, edited')).status).toBe(401)
    expect(await read()).toBe('live')
    expect(text.toJSON()).toBe('live')
    expect(await versions()).toContain('old, edited')
  })

  // It tries every 3 seconds, until someone comes back to it.
  test('that is left open does not fill the history', async () => {
    vi.useFakeTimers({ toFake: ['Date'] })
    const start = now
    try {
      for (let minute = 0; minute < 60; minute++) {
        now = start + minute * 60_000
        vi.setSystemTime(now)
        await type(`live ${minute}`)
        for (let i = 0; i < 20; i++) expect((await save('old')).status).toBe(401)
      }
    } finally {
      vi.useRealTimers()
    }
    const kept = await versions()
    expect(kept.filter((version) => version === 'old').length).toBeLessThan(2)
    expect(kept.filter((version) => version.startsWith('live')).length).toBeGreaterThan(40)
  })

  test('can still make a file, upload over one, rename and delete', async () => {
    expect((await save('new', 'new.scm')).status).toBe(204)
    expect((await save('new again', 'new.scm')).status).toBe(401)

    // It deletes a file before it uploads another.
    expect((await send('DELETE', '/fs/files/lab.scm')).status).toBe(204)
    expect((await send('DELETE', '/history/files/lab.scm')).status).toBe(204)
    expect((await save('uploaded')).status).toBe(204)
    expect(await read()).toBe('uploaded')
    // The live page is over, and its text is not lost.
    expect(await versions()).toContain('live')
    await type('late')
    expect(await read()).toBe('uploaded')

    const names = { body: { from: 'new.scm', to: 'lab2.scm' } }
    expect((await send('POST', '/fs/rename', names)).status).toBe(204)
    expect((await send('POST', '/history/rename', names)).status).toBe(204)
    expect(await read('lab2.scm')).toBe('new')
  })

  test('saves what is not a document as before', async () => {
    for (const name of ['a.png', '.config']) {
      expect((await save('one', name)).status).toBe(204)
      expect((await save('two', name)).status).toBe(204)
      expect(await read(name)).toBe('two')
    }
  })

  test('and everything where files are not edited live', async () => {
    stores = memoryStores(false)
    expect((await save('one')).status).toBe(204)
    expect((await save('two')).status).toBe(204)
    expect(await read()).toBe('two')
  })
})

// The next release, while a server does not edit files live.
describe('a page that says what it replaces', () => {
  const save = (contents: string, expected?: string) =>
    send('PUT', '/fs/files/lab.scm', {
      body: bytes(contents),
      client: '4.12.0',
      ifMatch: expected && `"${fingerprint(expected)}"`,
    })

  test('saves over that, and the live page sees it', async () => {
    expect((await save('live, edited', 'live')).status).toBe(204)
    expect(text.toJSON()).toBe('live, edited')
  })

  test('need not say which release it is', async () => {
    const { status } = await send('PUT', '/fs/files/lab.scm', {
      body: bytes('live, edited'),
      ifMatch: `"${fingerprint('live')}"`,
    })
    expect(status).toBe(204)
  })

  test('is told that someone types there', async () => {
    editTo(text, 'live, not stored yet')
    expect((await save('live, edited', 'live')).status).toBe(412)
    expect(text.toJSON()).toBe('live, not stored yet')
  })

  test('that does not, like a program, replaces it and keeps a version', async () => {
    editTo(text, 'typed')
    expect((await save('by a program')).status).toBe(204)
    expect(text.toJSON()).toBe('by a program')
    expect(await versions()).toContain('typed')
  })
})
