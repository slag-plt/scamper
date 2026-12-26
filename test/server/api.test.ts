import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { API_ROOT, route, type ApiResponse, type Stores } from '../../server/src/api'
import { fingerprint } from '../../src/fs/fs'
import type { HistoryIndex } from '../../src/history/history'
import type { Access, SharedFile, Sharing } from '../../src/live/sharing'
import { memoryStores } from '../../server/src/store'

let stores: ReturnType<typeof memoryStores>

/** Every request in this file is signed in as the same user unless stated. */
const USER = 'user-1'

beforeEach(() => {
  stores = memoryStores()
})

/** Issues one request against the current stores. */
function call(
  method: string,
  path: string,
  body?: unknown,
  now = new Date('2026-08-07T14:00:00.000Z'),
  userId: string | null = USER,
): Promise<ApiResponse> {
  return route({ method, path, body, now, userId }, stores)
}

/** Issues a request against a path below the file-system root. */
function fs(
  method: string,
  suffix: string,
  body?: unknown,
): Promise<ApiResponse> {
  return call(method, `${API_ROOT}/fs${suffix}`, body)
}

/** Issues a request against a path below the history root. */
function history(method: string, suffix: string, body?: unknown): Promise<ApiResponse> {
  return call(method, `${API_ROOT}/history${suffix}`, body)
}

/**
 * A file's contents as they travel: bytes, in both directions (#385). Text is
 * bytes that happen to be UTF-8, so the file routes need no second shape.
 */
function bytes(contents: string): Uint8Array {
  return new TextEncoder().encode(contents)
}

/** @returns the text of a byte reply, or undefined if it carried no bytes. */
function textOf(response: ApiResponse): string | undefined {
  return response.bytes === undefined
    ? undefined
    : new TextDecoder().decode(response.bytes)
}

describe('api routing', () => {
  test('every route is namespaced by API version', () => {
    // Old front-end releases stay live at their versioned URLs indefinitely
    // (see scripts/deploy), so one server serves many client versions at once
    // and the prefix is what lets a breaking change ship beside the old one.
    expect(API_ROOT).toBe('/api/v1')
  })

  test('health reports ok', async () => {
    expect(await call('GET', `${API_ROOT}/health`)).toEqual({
      status: 200,
      body: { status: 'ok', api: API_ROOT, version: APP_VERSION },
    })
  })

  // A server whose database is down answers every request as though nobody
  // were signed in, because reading a session is itself a query. Health has to
  // report that, or the IDE tells a student their session ended and offers a
  // sign-in that cannot work either.
  describe('with storage out of reach', () => {
    let unreachable: Stores

    beforeEach(() => {
      unreachable = { ...stores, reachable: () => Promise.resolve(false) }
    })

    test('health reports degraded, so the IDE can go offline', async () => {
      expect(
        await route(
          {
            method: 'GET',
            path: `${API_ROOT}/health`,
            now: new Date(),
            userId: null,
          },
          unreachable,
        ),
      ).toEqual({
        status: 503,
        body: { status: 'degraded', api: API_ROOT, version: APP_VERSION },
      })
    })

    test('a request without a session is 503, not "not signed in"', async () => {
      expect(
        await route(
          {
            method: 'GET',
            path: `${API_ROOT}/fs/files`,
            now: new Date(),
            userId: null,
          },
          unreachable,
        ),
      ).toEqual({ status: 503, body: { error: 'Storage is unavailable' } })
    })
  })

  test('an unclaimed path is a 404', async () => {
    expect((await call('GET', `${API_ROOT}/nope`)).status).toBe(404)
  })

  test('an unversioned path is not served', async () => {
    expect((await call('GET', '/health')).status).toBe(404)
    expect((await call('GET', '/fs/files')).status).toBe(404)
  })

  test('a known path under the wrong method is a 405', async () => {
    expect((await fs('DELETE', '/files')).status).toBe(405)
    expect((await fs('GET', '/rename')).status).toBe(405)
  })
})

describe('file routes', () => {
  test('a fresh store lists nothing', async () => {
    expect(await fs('GET', '/files')).toEqual({ status: 200, body: { files: [] } })
  })

  test('a saved file round-trips', async () => {
    expect((await fs('PUT', '/files/hello.scm', bytes('(+ 1 2)'))).status).toBe(204)
    const response = await fs('GET', '/files/hello.scm')
    expect(response.status).toBe(200)
    expect(textOf(response)).toBe('(+ 1 2)')
  })

  test('bytes survive a round trip unchanged, not just text', async () => {
    // The point of the byte routes (#385): a PNG's header is not valid UTF-8,
    // and anything that decoded it on the way through would corrupt it.
    const png = new Uint8Array([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0xff])
    await fs('PUT', '/files/cat.png', png)

    expect((await fs('GET', '/files/cat.png')).bytes).toEqual(png)
  })

  test('saving over a file replaces its contents', async () => {
    await fs('PUT', '/files/a.scm', bytes('first'))
    await fs('PUT', '/files/a.scm', bytes('second'))
    expect(textOf(await fs('GET', '/files/a.scm'))).toBe('second')
  })

  test('a save whose body is not bytes is a 400, not a silent empty file', async () => {
    expect((await fs('PUT', '/files/a.scm', { contents: 'x' })).status).toBe(400)
    expect((await fs('PUT', '/files/a.scm', undefined)).status).toBe(400)
    expect((await fs('GET', '/files/a.scm')).status).toBe(404)
  })

  test('an empty body is an empty file, not a 400', async () => {
    // A student can save an empty file, and with the contents *being* the body
    // there is no field left to call missing. Only the body's shape is
    // rejected above; emptiness is a legitimate value (#385).
    expect((await fs('PUT', '/files/empty.scm', bytes(''))).status).toBe(204)
    const response = await fs('GET', '/files/empty.scm')
    expect(response.status).toBe(200)
    expect(textOf(response)).toBe('')
  })

  test('reading a missing file is a 404', async () => {
    expect((await fs('GET', '/files/ghost.scm')).status).toBe(404)
  })

  test('deleting removes the file', async () => {
    await fs('PUT', '/files/a.scm', bytes('x'))
    expect((await fs('DELETE', '/files/a.scm')).status).toBe(204)
    expect((await fs('GET', '/files/a.scm')).status).toBe(404)
  })

  test('deleting marks its history, which can still be read', async () => {
    await fs('PUT', '/files/a.scm', bytes('x'))
    await history('POST', '/files/a.scm', { contents: 'x' })
    await fs('DELETE', '/files/a.scm')
    expect((await history('GET', '/files')).body).toEqual({
      files: [{ filename: 'a.scm', deletedAt: '2026-08-07T14:00:00.000Z' }],
    })
  })

  test('deleting a missing file is a 404', async () => {
    expect((await fs('DELETE', '/files/ghost.scm')).status).toBe(404)
  })

  test('a filename is one encoded segment, so odd names survive', async () => {
    const name = 'my program (v2).scm'
    await fs('PUT', `/files/${encodeURIComponent(name)}`, bytes('x'))

    expect(textOf(await fs('GET', `/files/${encodeURIComponent(name)}`))).toBe('x')
    expect((await fs('GET', '/files')).body).toEqual({
      files: [{ name, preview: 'x', isDirectory: false }],
    })
  })
})

describe('a save that expects some text', () => {
  /** Saves `contents` to `a.scm`, sending `ifMatch` as the header. */
  const save = (contents: string, ifMatch: string) =>
    route(
      {
        method: 'PUT',
        path: `${API_ROOT}/fs/files/a.scm`,
        body: bytes(contents),
        ifMatch,
        now: new Date(),
        userId: USER,
      },
      stores,
    )

  test('goes ahead over that text, and answers 412 over any other', async () => {
    await fs('PUT', '/files/a.scm', bytes('one'))

    expect((await save('two', `"${fingerprint('one')}"`)).status).toBe(204)
    expect((await save('three', `"${fingerprint('one')}"`)).status).toBe(412)
    expect(textOf(await fs('GET', '/files/a.scm'))).toBe('two')
  })

  // Clients drop a byte order mark when they decode, so it cannot count.
  test('compares the text as a client reads it', async () => {
    await fs('PUT', '/files/a.scm', new Uint8Array([0xef, 0xbb, 0xbf, 0x61]))
    expect((await save('b', `"${fingerprint('a')}"`)).status).toBe(204)
  })
})

describe('rename', () => {
  test('moves contents and frees the old name', async () => {
    await fs('PUT', '/files/old.scm', bytes('x'))

    expect((await fs('POST', '/rename', { from: 'old.scm', to: 'new.scm' })).status).toBe(204)
    expect((await fs('GET', '/files/old.scm')).status).toBe(404)
    expect(textOf(await fs('GET', '/files/new.scm'))).toBe('x')
  })

  test('overwrites the destination when it already exists', async () => {
    await fs('PUT', '/files/old.scm', bytes('keep'))
    await fs('PUT', '/files/new.scm', bytes('clobber'))

    expect((await fs('POST', '/rename', { from: 'old.scm', to: 'new.scm' })).status).toBe(204)
    expect(textOf(await fs('GET', '/files/new.scm'))).toBe('keep')
  })

  test('renaming a missing file is a 404', async () => {
    expect((await fs('POST', '/rename', { from: 'ghost.scm', to: 'x.scm' })).status).toBe(404)
  })

  // The connection can fail before the request that moves the history.
  test('takes the history along', async () => {
    await fs('PUT', '/files/old.scm', bytes('x'))
    await history('POST', '/files/old.scm', { contents: 'x' })
    await fs('POST', '/rename', { from: 'old.scm', to: 'new.scm' })
    expect((await history('GET', '/files')).body).toEqual({ files: [{ filename: 'new.scm' }] })

  })

  // Clients ask for the history separately too. By then, another computer that has
  // the file open may have saved it under its old name again.
  test('and a later request to do so leaves every history alone', async () => {
    await fs('PUT', '/files/old.scm', bytes('x'))
    await history('POST', '/files/old.scm', { contents: 'x' })
    await fs('POST', '/rename', { from: 'old.scm', to: 'new.scm' })
    await history('POST', '/files/old.scm', { contents: 'typed there' })

    expect((await history('POST', '/rename', { from: 'old.scm', to: 'new.scm' })).status).toBe(204)
    expect((await history('DELETE', '/files/new.scm')).status).toBe(204)
    expect((await history('GET', '/files')).body).toEqual({
      files: [{ filename: 'new.scm' }, { filename: 'old.scm' }],
    })
    const { snapshots } = (await history('GET', '/files/new.scm')).body as HistoryIndex
    expect((await history('GET', `/files/new.scm/${snapshots[0].id}`)).body)
      .toEqual({ contents: 'x' })
  })

  test('a rename missing a field is a 400', async () => {
    expect((await fs('POST', '/rename', { from: 'a.scm' })).status).toBe(400)
  })
})

describe('listing', () => {
  test('carries a preview so the client need not read every file', async () => {
    // The client computing previews would cost one request per file; this is
    // the whole reason the listing is a single round trip.
    await fs('PUT', '/files/a.scm', bytes('one\ntwo\nthree\nfour\nfive\nsix'))

    expect((await fs('GET', '/files')).body).toEqual({
      files: [
        {
          name: 'a.scm',
          preview: 'one\ntwo\nthree\nfour\nfive',
          isDirectory: false,
        },
      ],
    })
  })

  test('carries no preview for a dotted name, matching the OPFS backend', async () => {
    // A file's history lives beside it as `.{filename}.history` and holds up
    // to fifty whole snapshots. Previewing one would put every past version of
    // every file into a listing that never displays them.
    await fs('PUT', '/files/.hello.scm.history', bytes('lots\nand\nlots'))
    await fs('PUT', '/files/hello.scm', bytes('shown'))

    expect((await fs('GET', '/files')).body).toEqual({
      files: [
        { name: '.hello.scm.history', preview: null, isDirectory: false },
        { name: 'hello.scm', preview: 'shown', isDirectory: false },
      ],
    })
  })

  test('carries no preview for a binary name', async () => {
    // A preview is text, and an image has no opening lines to show. Reading
    // one to build a preview it cannot display is the worst of both (#385).
    await fs('PUT', '/files/cat.png', new Uint8Array([0x89, 0x50, 0x4e, 0x47]))
    await fs('PUT', '/files/hello.scm', bytes('shown'))

    expect((await fs('GET', '/files')).body).toEqual({
      files: [
        { name: 'cat.png', preview: null, isDirectory: false },
        { name: 'hello.scm', preview: 'shown', isDirectory: false },
      ],
    })
  })

  test('is sorted by name, matching the OPFS backend', async () => {
    for (const name of ['c.scm', 'a.scm', 'b.scm']) {
      await fs('PUT', `/files/${name}`, bytes(''))
    }

    const { files } = (await fs('GET', '/files')).body as { files: { name: string }[] }
    expect(files.map((file) => file.name)).toEqual(['a.scm', 'b.scm', 'c.scm'])
  })
})

describe('sessions', () => {
  const NOW = new Date('2026-08-07T14:00:00.000Z')

  /** Issues a request with no session at all. */
  function anonymous(method: string, path: string, body?: unknown) {
    return call(method, path, body, NOW, null)
  }

  test('health answers without a session', async () => {
    // A client asks this before anyone has signed in, so it cannot require one.
    expect((await anonymous('GET', `${API_ROOT}/health`)).status).toBe(200)
  })

  test('every other route is refused without a session', async () => {
    const routes: [string, string][] = [
      ['GET', `${API_ROOT}/fs/files`],
      ['GET', `${API_ROOT}/fs/files/hello.scm`],
      ['PUT', `${API_ROOT}/fs/files/hello.scm`],
      ['DELETE', `${API_ROOT}/fs/files/hello.scm`],
      ['POST', `${API_ROOT}/fs/rename`],
      ['GET', `${API_ROOT}/history/files`],
      ['GET', `${API_ROOT}/history/files/hello.scm`],
      ['GET', `${API_ROOT}/history/files/hello.scm/1`],
      ['POST', `${API_ROOT}/history/files/hello.scm`],
      ['DELETE', `${API_ROOT}/history/files/hello.scm`],
      ['POST', `${API_ROOT}/history/rename`],
    ]

    for (const [method, path] of routes) {
      const reply = await anonymous(method, path, { contents: 'x' })
      // Compared as a labelled string so a failure names the route.
      expect(`${method} ${path} -> ${reply.status.toString()}`).toBe(
        `${method} ${path} -> 401`,
      )
    }
  })

  test("one user cannot see or read another user's files", async () => {
    await call('PUT', `${API_ROOT}/fs/files/hello.scm`, { contents: 'ada' })

    const listed = await call(
      'GET',
      `${API_ROOT}/fs/files`,
      undefined,
      NOW,
      'user-2',
    )
    expect(listed.body).toEqual({ files: [] })

    const read = await call(
      'GET',
      `${API_ROOT}/fs/files/hello.scm`,
      undefined,
      NOW,
      'user-2',
    )
    expect(read.status).toBe(404)
  })

  test("a guessed snapshot id does not reach another user's history", async () => {
    await call('POST', `${API_ROOT}/history/files/hello.scm`, {
      contents: 'ada',
    })
    const { snapshots } = (
      await call('GET', `${API_ROOT}/history/files/hello.scm`)
    ).body as { snapshots: { id: string }[] }
    expect(snapshots).toHaveLength(1)

    // Snapshot ids are sequential, so they are guessable by design; what stops
    // a guess is that reading one is scoped to the asking user's history.
    const stolen = await call(
      'GET',
      `${API_ROOT}/history/files/hello.scm/${snapshots[0].id}`,
      undefined,
      NOW,
      'user-2',
    )
    expect(stolen.status).toBe(404)
  })
})

describe('opening a file to edit it live', () => {
  const open = (body: unknown, method = 'POST') =>
    call(method, `${API_ROOT}/documents`, body)

  test('gives the id of its document, the same each time', async () => {
    stores = memoryStores(true)
    await fs('PUT', '/files/a.scm', bytes('one'))
    const opened = await open({ name: 'a.scm' })
    expect(opened).toEqual({ status: 200, body: { docId: expect.any(String) as string } })
    expect(await open({ name: 'a.scm' })).toEqual(opened)
  })

  test('says why it cannot', async () => {
    stores = memoryStores(true)
    await fs('PUT', '/files/a.png', bytes('one'))
    expect(await open({ name: 'a.png' }))
      .toEqual({ status: 409, body: { reason: 'not-a-document' } })
    expect((await open({ name: 'none.scm' })).status).toBe(404)
    expect((await open({})).status).toBe(400)
    expect((await open({ name: 'a.png' }, 'GET')).status).toBe(405)
  })

  test('is off unless the server is told otherwise', async () => {
    await fs('PUT', '/files/a.scm', bytes('one'))
    expect(await open({ name: 'a.scm' })).toEqual({ status: 409, body: { reason: 'off' } })
  })
})

describe('sharing a file', () => {
  const OTHER = 'user-2'
  const NAME = 'labs/lab 1.scm'
  const PATH = `/sharing/${encodeURIComponent(NAME)}`

  beforeEach(async () => {
    stores = memoryStores(true)
    await fs('PUT', `/files/${encodeURIComponent(NAME)}`, bytes('one'))
  })

  afterEach(() => { vi.restoreAllMocks() })

  const as = (userId: string | null, method: string, path: string, body?: unknown) =>
    call(method, `${API_ROOT}${path}`, body, undefined, userId)

  /** Has the other user follow a link of the file's. @returns the file, as they see it */
  async function join(access: Access): Promise<SharedFile> {
    const { links } = (await as(USER, 'PUT', `${PATH}/links/${access}`)).body as Sharing
    const joined = await as(OTHER, 'POST', '/shared', { link: links[access] })
    expect(joined).toMatchObject({ status: 200, body: { kind: 'shared' } })
    return joined.body as SharedFile
  }

  test('its owner makes a link, and sees who has followed it', async () => {
    expect(await as(USER, 'GET', PATH)).toEqual({ status: 200, body: { links: {}, members: [] } })
    const { id } = await join('view')
    expect((await as(USER, 'GET', PATH)).body).toEqual({
      links: { view: expect.any(String) as string },
      members: [{ id: OTHER, name: OTHER, access: 'view' }],
    })
    expect((await as(OTHER, 'GET', '/shared')).body)
      .toEqual({ files: [{ id, name: NAME, owner: USER, access: 'view' }] })
  })

  test('each change answers who has the file then', async () => {
    await join('edit')
    const members = [{ id: OTHER, name: OTHER, access: 'edit' }]
    expect(await as(USER, 'DELETE', `${PATH}/links/edit`))
      .toEqual({ status: 200, body: { links: {}, members } })
    expect(await as(USER, 'DELETE', `${PATH}/members/${OTHER}`))
      .toEqual({ status: 200, body: { links: {}, members: [] } })
    await join('edit')
    expect(await as(USER, 'DELETE', PATH))
      .toEqual({ status: 200, body: { links: {}, members: [] } })
    expect((await as(OTHER, 'GET', '/shared')).body).toEqual({ files: [] })
  })

  test('whoever it is shared with reads it and opens its document', async () => {
    const { id } = await join('view')
    expect(textOf(await as(OTHER, 'GET', `/shared/${id}`))).toBe('one')
    const { docId } = (await as(USER, 'POST', '/documents', { name: NAME })).body as {
      docId: string
    }
    expect(await as(OTHER, 'POST', '/documents', { file: id })).toEqual({
      status: 200,
      body: { docId, file: { id, name: NAME, owner: USER, access: 'view' } },
    })
  })

  test('only whoever may edit it sees its history', async () => {
    await history('POST', `/files/${encodeURIComponent(NAME)}`, { contents: 'zero' })
    const { id } = await join('view')
    expect((await as(OTHER, 'GET', `/shared/${id}/history`)).status).toBe(404)
    await join('edit')
    const { snapshots } = (await as(OTHER, 'GET', `/shared/${id}/history`)).body as HistoryIndex
    const version = `/shared/${id}/history/${snapshots[0].id}`
    expect((await as(OTHER, 'GET', version)).body).toEqual({ contents: 'zero' })
    expect((await as(OTHER, 'GET', `/shared/${id}/history/999`)).status).toBe(404)
  })

  test('whoever has it cannot change it other than live, nor share it', async () => {
    const { id } = await join('edit')
    expect((await as(OTHER, 'PUT', `/shared/${id}`, bytes('two'))).status).toBe(405)
    expect((await as(OTHER, 'POST', `/shared/${id}/history`, { contents: 'two' })).status).toBe(405)
    expect((await as(OTHER, 'PUT', `${PATH}/links/edit`)).status).toBe(404)
    expect((await as(OTHER, 'DELETE', `${PATH}/members/${OTHER}`)).status).toBe(404)
    expect((await as(USER, 'GET', PATH)).body).toMatchObject({ members: [{ id: OTHER }] })
  })

  test('its id never leads to another file that has its name by then', async () => {
    const { id } = await join('edit')
    const file = { owner: USER, name: NAME }
    /** Has the owner put another file in its place, just as it is asked for. */
    const swap = async () => {
      await stores.documents.rename(file, 'other.scm')
      await stores.documents.write(file, bytes('private'))
      await stores.history.record(USER, NAME, 'private', new Date(), true)
    }
    for (const path of [`/shared/${id}`, `/shared/${id}/history`]) {
      const found = await stores.shareStore.find(OTHER, id)
      vi.spyOn(stores.shareStore, 'find').mockImplementationOnce(async () => {
        await swap()
        return found
      })
      expect((await as(OTHER, 'GET', path)).status).toBe(404)
      await stores.documents.rename({ owner: USER, name: 'other.scm' }, NAME)
    }
  })

  test('its id is never taken for a file of one\'s own', async () => {
    const { id } = await join('edit')
    await as(OTHER, 'PUT', '/fs/files/a.scm', bytes('mine'))
    expect((await as(OTHER, 'POST', '/documents', { file: id, name: 'a.scm' })).status).toBe(400)
  })

  test('giving it up leaves it with its owner', async () => {
    const { id } = await join('edit')
    expect((await as(OTHER, 'DELETE', `/shared/${id}`)).status).toBe(204)
    expect((await as(OTHER, 'DELETE', `/shared/${id}`)).status).toBe(404)
    expect((await fs('GET', `/files/${encodeURIComponent(NAME)}`)).status).toBe(200)
  })

  test('nobody else gets at it by its id', async () => {
    const { id } = await join('edit')
    const requests: [string, string, unknown?][] = [
      ['GET', `/shared/${id}`], ['DELETE', `/shared/${id}`], ['GET', `/shared/${id}/history`],
      ['POST', '/documents', { file: id }],
    ]
    for (const [method, path, body] of requests) {
      expect((await as('user-3', method, path, body)).status).toBe(404)
      // It is its owner's by name only.
      expect((await as(USER, method, path, body)).status).toBe(404)
      expect((await as(null, method, path, body)).status).toBe(401)
    }
  })

  test('a link that is not there leads nowhere, and its owner to the file', async () => {
    expect((await as(OTHER, 'POST', '/shared', { link: 'none' })).status).toBe(404)
    expect((await as(OTHER, 'POST', '/shared', {})).status).toBe(400)
    const { links } = (await as(USER, 'PUT', `${PATH}/links/edit`)).body as Sharing
    expect((await as(USER, 'POST', '/shared', { link: links.edit })).body)
      .toEqual({ kind: 'mine', name: NAME })
  })

  test('what is not there is not found', async () => {
    const { id } = await join('edit')
    for (const path of [
      '/sharing/none.scm', `${PATH}/links/own`, `${PATH}/links`, `${PATH}/members`,
      `${PATH}/other`, `${PATH}/links/edit/x`, '/shared/none', `/shared/${id}/other`,
    ]) {
      expect((await as(path.startsWith('/shared') ? OTHER : USER, 'GET', path)).status).toBe(404)
    }
    expect((await as(USER, 'POST', PATH)).status).toBe(405)
    expect((await as(USER, 'PUT', '/sharing/none.scm/links/edit')).status).toBe(404)
  })

  test('there is none where files are not edited live', async () => {
    stores = memoryStores(false)
    await fs('PUT', '/files/a.scm', bytes('one'))
    for (const path of ['/shared', '/sharing/a.scm']) {
      expect((await as(USER, 'GET', path)).status).toBe(404)
    }
  })
})
