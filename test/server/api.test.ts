import { beforeEach, describe, expect, test, vi } from 'vitest'
import { API_ROOT, route, type ApiResponse, type Stores } from '../../server/src/api'
import { fingerprint } from '../../src/fs/fs'
import type { HistoryIndex } from '../../src/history/history'
import { memoryStores } from '../../server/src/store'
import { SCRATCH, USER } from '../stubs/file-server'

let stores: ReturnType<typeof memoryStores>

/** Where the files are of whoever every request here is signed in as, unless stated. */
const PROJECT = `${API_ROOT}/projects/${SCRATCH}`

beforeEach(async () => {
  stores = memoryStores()
  // As opening the page does.
  await stores.projects.scratchOf(USER)
})

/** Issues one request against the current stores, as a page of this version does. */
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
  return call(method, `${PROJECT}/fs${suffix}`, body)
}

/** Issues a request against a path below the history root. */
function history(method: string, suffix: string, body?: unknown): Promise<ApiResponse> {
  return call(method, `${PROJECT}/history${suffix}`, body)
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
            path: `${PROJECT}/fs/files`,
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

  // Their pages take that as a session that has ended, and load themselves again.
  test('a page of 4.11.0 or older is told to load again', async () => {
    await fs('PUT', '/files/a.scm', bytes('one'))
    for (const [method, path] of [
      ['GET', '/fs/files'], ['PUT', '/fs/files/a.scm'], ['DELETE', '/fs/files/a.scm'],
      ['POST', '/fs/rename'], ['GET', '/history/files'], ['POST', '/history/files/a.scm'],
      ['DELETE', '/history/files/a.scm'],
    ]) {
      const { status } = await call(method, API_ROOT + path, bytes('two'))
      expect(status, `${method} ${path}`).toBe(401)
    }
    expect(textOf(await fs('GET', '/files/a.scm'))).toBe('one')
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

  test('its history names who saved it', async () => {
    await fs('PUT', '/files/a.scm', bytes('x'))
    await history('POST', '/files/a.scm', { contents: 'x' })
    const { snapshots } = (await history('GET', '/files/a.scm')).body as HistoryIndex
    expect(snapshots.map(({ authors }) => authors)).toEqual([[{ id: USER, name: USER }]])
  })

  test('deleting marks its history, which can still be read', async () => {
    await fs('PUT', '/files/a.scm', bytes('x'))
    await history('POST', '/files/a.scm', { contents: 'x' })
    await fs('DELETE', '/files/a.scm')
    expect((await history('GET', '/files')).body).toEqual({
      files: [{ filename: 'a.scm', deletedAt: '2026-08-07T14:00:00.000Z' }],
    })
  })

  test('its history can be deleted too, once it is, and by its owner', async () => {
    const forget = (user = USER) =>
      call('DELETE', `${PROJECT}/history/files/a.scm`, undefined, undefined, user)
    const listed = async () => ((await history('GET', '/files')).body as { files: object[] }).files
    await fs('PUT', '/files/a.scm', bytes('x'))
    expect((await forget()).status).toBe(409)
    await fs('DELETE', '/files/a.scm')

    const role = vi.spyOn(stores.projects, 'roleOf')
    for (const [other, status] of [['edit', 403], ['instructor', 403], ['view', 403]] as const) {
      role.mockResolvedValue(other)
      expect((await forget('user-2')).status, other).toBe(status)
    }
    role.mockRestore()
    expect(await listed()).toHaveLength(1)

    expect((await forget()).status).toBe(204)
    expect(await listed()).toEqual([])
    expect((await forget()).status).toBe(409)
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
        path: `${PROJECT}/fs/files/a.scm`,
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

  // By then, another computer may have saved a file under the old name again.
  test('and a later request to do so leaves every history alone', async () => {
    await fs('PUT', '/files/old.scm', bytes('x'))
    await history('POST', '/files/old.scm', { contents: 'x' })
    await fs('POST', '/rename', { from: 'old.scm', to: 'new.scm' })
    await history('POST', '/files/old.scm', { contents: 'typed there' })

    expect((await history('POST', '/rename', { from: 'old.scm', to: 'new.scm' })).status).toBe(404)
    expect((await history('DELETE', '/files/new.scm')).status).toBe(409)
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

describe('asking whether a version has some contents', () => {
  test('answers for any version of that file', async () => {
    await history('POST', '/files/a.scm', { contents: 'one', force: true })
    await history('POST', '/files/a.scm', { contents: 'two', force: true })

    const has = async (name: string, contents: string) =>
      (await history('POST', `/files/${name}/has`, { contents })).body
    expect(await has('a.scm', 'one')).toEqual({ has: true })
    expect(await has('a.scm', 'three')).toEqual({ has: false })
    expect(await has('b.scm', 'one')).toEqual({ has: false })
    // Asking adds nothing.
    const { snapshots } = (await history('GET', '/files/a.scm')).body as HistoryIndex
    expect(snapshots).toHaveLength(2)
  })

  test('needs the contents, in a POST', async () => {
    expect((await history('POST', '/files/a.scm/has', {})).status).toBe(400)
    expect((await history('GET', '/files/a.scm/has')).status).toBe(405)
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
      ['GET', '/projects'],
      ['GET', '/labs'],
      ['GET', '/admin/overview'],
      ...[`/projects/${SCRATCH}`, ''].flatMap((root): [string, string][] => [
        ['GET', `${root}/fs/files`],
        ['GET', `${root}/fs/files/hello.scm`],
        ['PUT', `${root}/fs/files/hello.scm`],
        ['DELETE', `${root}/fs/files/hello.scm`],
        ['POST', `${root}/fs/rename`],
        ['GET', `${root}/history/files`],
        ['GET', `${root}/history/files/hello.scm`],
        ['GET', `${root}/history/files/hello.scm/1`],
        ['POST', `${root}/history/files/hello.scm`],
        ['POST', `${root}/history/files/hello.scm/has`],
      ]),
    ]

    for (const [method, path] of routes) {
      const reply = await anonymous(method, API_ROOT + path, { contents: 'x' })
      // Compared as a labelled string so a failure names the route.
      expect(`${method} ${path} -> ${reply.status.toString()}`).toBe(
        `${method} ${path} -> 401`,
      )
    }
  })

  test("a guessed snapshot id does not reach another user's history", async () => {
    await history('POST', '/files/hello.scm', { contents: 'ada' })
    const { snapshots } = (await history('GET', '/files/hello.scm')).body as HistoryIndex
    expect(snapshots).toHaveLength(1)

    // Snapshot ids are sequential, so they are guessable by design; what stops
    // a guess is that reading one is scoped to the files of one project.
    const theirs = `${API_ROOT}/projects/${await stores.projects.scratchOf('user-2')}`
    const stolen = await call(
      'GET',
      `${theirs}/history/files/hello.scm/${snapshots[0].id}`,
      undefined,
      NOW,
      'user-2',
    )
    expect(stolen.status).toBe(404)

    // Nor does asking for its contents tell anything.
    const asked = await call(
      'POST',
      `${theirs}/history/files/hello.scm/has`,
      { contents: 'ada' },
      NOW,
      'user-2',
    )
    expect(asked.body).toEqual({ has: false })
  })
})

// The browser sends the cookie along from any host beside this one (#985).
describe('a page of another site', () => {
  const ask = (method: string, path: string, isFromSite: boolean | undefined, body?: unknown) =>
    route({ method, path, body, isFromSite, now: new Date(), userId: USER }, stores)

  test.each<[string, string, unknown]>([
    ['PUT', `${PROJECT}/fs/files/a.scm`, bytes('two')],
    ['DELETE', `${PROJECT}/fs/files/a.scm`, undefined],
    ['POST', `${PROJECT}/fs/rename`, { from: 'a.scm', to: 'b.scm' }],
    ['POST', `${PROJECT}/history/files/a.scm`, { contents: 'one', force: true }],
    ['POST', `${API_ROOT}/projects`, { name: 'Lab' }],
    ['POST', `${API_ROOT}/projects/join`, { link: 'x' }],
    ['POST', `${API_ROOT}/labs`, { name: 'Lab' }],
  ])('has nothing changed by %s %s', async (method, path, body) => {
    const everything = async () => [
      await call('GET', `${API_ROOT}/projects`), textOf(await fs('GET', '/files/a.scm')),
      await fs('GET', '/files'), await history('GET', '/files'),
    ]
    await fs('PUT', '/files/a.scm', bytes('one'))
    const before = await everything()
    expect((await ask(method, path, false, body)).status).toBe(403)
    expect(await everything()).toEqual(before)
  })

  // One of an administrator's is noted in the log, for instance.
  test('gets no answer to what changes nothing either', async () => {
    expect((await ask('GET', `${PROJECT}/fs/files`, false)).status).toBe(403)
    expect((await ask('GET', `${PROJECT}/fs/files`, true)).status).toBe(200)
  })

  test('is not what a script is, which does not say where it is from', async () => {
    const url = `${PROJECT}/fs/files/a.scm`
    expect((await ask('PUT', url, undefined, bytes('by a script'))).status).toBe(204)
  })
})

describe('opening a file to edit it live', () => {
  const open = (body: unknown, method = 'POST') =>
    call(method, `${PROJECT}/documents`, body)

  test('gives the id of its document, the same each time', async () => {
    await fs('PUT', '/files/a.scm', bytes('one'))
    const opened = await open({ name: 'a.scm' })
    expect(opened).toEqual({ status: 200, body: { docId: expect.any(String) as string } })
    expect(await open({ name: 'a.scm' })).toEqual(opened)
  })

  test('says why it cannot', async () => {
    await fs('PUT', '/files/a.png', bytes('one'))
    expect(await open({ name: 'a.png' }))
      .toEqual({ status: 409, body: { reason: 'not-a-document' } })
    expect((await open({ name: 'none.scm' })).status).toBe(404)
    expect((await open({})).status).toBe(400)
    expect((await open({ name: 'a.png' }, 'GET')).status).toBe(405)
  })
})
