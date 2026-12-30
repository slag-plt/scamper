import { beforeEach, describe, expect, test, vi } from 'vitest'
import * as Y from 'yjs'

import { API_ROOT, route, type ApiRequest } from '../../server/src/api'
import { memoryStores } from '../../server/src/store'
import { fingerprint } from '../../src/fs/fs'
import type { HistoryIndex } from '../../src/history/history'
import { editTo, textIn } from '../../src/live/text'
import { SCRATCH, USER } from '../stubs/file-server'

// Files are edited live from #902 on, but a page that no socket gets through to saves a
// file as a whole, and so does a script. What follows is what they send, while another
// page has the file open live.

let stores: ReturnType<typeof memoryStores>
/** What the other page and the server have. */
let text: Y.Text
let docId: string

const bytes = (contents: string) => new TextEncoder().encode(contents)

const send = (method: string, path: string, rest: Partial<ApiRequest> = {}) =>
  route({
    method, path: `${API_ROOT}/projects/${SCRATCH}${path}`, now: new Date(), userId: USER, ...rest,
  }, stores)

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
  stores = memoryStores()
  await stores.projects.scratchOf(USER)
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

describe('a save that says what it replaces', () => {
  const save = (contents: string, expected?: string) =>
    send('PUT', '/fs/files/lab.scm', {
      body: bytes(contents),
      ifMatch: expected && `"${fingerprint(expected)}"`,
    })

  test('saves over that, and the live page sees it', async () => {
    expect((await save('live, edited', 'live')).status).toBe(204)
    expect(text.toJSON()).toBe('live, edited')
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
