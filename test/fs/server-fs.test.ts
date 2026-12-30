import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { setAccount } from '../../src/fs/account'
import { ServerFileSystem } from '../../src/fs/server'
import { ServerUnreachableError } from '../../src/fs/unreachable'
import { serverBackend } from '../../src/fs'
import { memoryStores } from '../../server/src/store'
import { BASE_URL, SCRATCH, SCRATCH_PROJECT, SCRATCH_URL, USER, answer } from '../stubs/file-server'

/** One request the client made, as the fake server saw it. */
interface Seen {
  method: string
  path: string
  credentials: RequestCredentials | undefined
  headers: Headers
}

let stores: ReturnType<typeof memoryStores>
let seen: Seen[]

/** Puts the server's own routes behind `fetch`, noting each request. */
function installFakeServer(): void {
  vi.stubGlobal('fetch', (input: string | URL, init?: RequestInit) => {
    seen.push({
      method: init?.method ?? 'GET',
      path: new URL(input.toString()).pathname,
      credentials: init?.credentials,
      headers: new Headers(init?.headers),
    })
    return answer(stores, input, init)
  })
}

/** A file's contents as the store holds them: bytes, not text (#385). */
function bytes(contents: string): Uint8Array {
  return new TextEncoder().encode(contents)
}

/** @returns how many requests the client has made so far */
function requestCount(): number {
  return seen.length
}

beforeEach(async () => {
  stores = memoryStores()
  await stores.projects.scratchOf(USER)
  seen = []
  installFakeServer()
})

afterEach(() => {
  vi.unstubAllGlobals()
})

describe('ServerFileSystem', () => {
  test('saves and loads a file', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)

    await fs.saveFile('hello.scm', '(+ 1 2)')
    expect(await fs.loadFile('hello.scm')).toBe('(+ 1 2)')
  })

  test('says on every request which version of Scamper it is', async () => {
    const { fs, history } = serverBackend(BASE_URL, SCRATCH_PROJECT)
    await fs.saveFile('a.scm', 'one')
    await fs.saveFile('a.scm', 'two', 'one')
    await fs.loadFile('a.scm')
    await fs.renameFile('a.scm', 'b.scm')
    await fs.deleteFile('b.scm')
    await history.record('a.scm', 'one', new Date())
    const { snapshots } = await history.index('a.scm')
    await history.read('a.scm', snapshots[0].id)

    for (const { method, path, headers } of seen) {
      expect(headers.get('Scamper-Client'), `${method} ${path}`).toBe(APP_VERSION)
    }
    // And still says what it said before.
    const saves = seen.filter(({ method }) => method === 'PUT')
    expect(saves.map(({ headers }) => headers.get('Content-Type')))
      .toEqual(['application/octet-stream', 'application/octet-stream'])
    expect(saves.map(({ headers }) => headers.has('If-Match'))).toEqual([false, true])
  })

  test('says on every request whose files the page shows, if there are accounts', async () => {
    const { fs, history } = serverBackend(BASE_URL, SCRATCH_PROJECT)
    await fs.saveFile('a.scm', 'one')
    setAccount('ada')
    await fs.loadFile('a.scm')
    await history.read('a.scm', '1')
    setAccount(null)
    expect(seen.map(({ headers }) => headers.get('Scamper-Account')))
      .toEqual([null, 'ada', 'ada'])
  })

  test('lists what the server holds, previews included', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.saveFile('hello.scm', 'one\ntwo')

    expect(await fs.getFileList()).toEqual([
      { name: 'hello.scm', preview: 'one\ntwo', isDirectory: false },
    ])
  })

  test('deletes a file', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.saveFile('a.scm', 'x')
    await fs.deleteFile('a.scm')

    expect(await fs.getFileList()).toEqual([])
  })

  test('renames in one request rather than copy-then-delete', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.saveFile('old.scm', 'x')
    seen = []

    await fs.renameFile('old.scm', 'new.scm')

    // An interruption partway through a copy-then-delete pair would leave the
    // user with two copies or none, so this must stay a single call.
    expect(requestCount()).toBe(1)
    expect(await fs.loadFile('new.scm')).toBe('x')
  })

  test('a trailing slash on the base URL does not double up', async () => {
    const fs = ServerFileSystem.create(`${SCRATCH_URL}/`)
    await fs.getFileList()

    expect(seen[0].path).toBe(new URL(`${SCRATCH_URL}/fs/files`).pathname)
  })

  test('sends credentials so the session cookie rides along', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.getFileList()

    expect(seen[0].credentials).toBe('include')
  })

  test('a name with spaces and parens round-trips', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    const name = 'my program (v2).scm'

    await fs.saveFile(name, 'x')
    expect(await fs.loadFile(name)).toBe('x')
    expect((await fs.getFileList())[0].name).toBe(name)
  })

  // #570: a folder is a part of the name, which stays one segment of the path.
  test('keeps a file in a folder, and its history when it moves', async () => {
    const { fs, history: saves } = serverBackend(BASE_URL, SCRATCH_PROJECT)
    await fs.saveFile('labs/week 1/lab1.scm', 'x')
    await saves.record('labs/week 1/lab1.scm', 'x', new Date(), { force: true })
    expect(await fs.loadFile('labs/week 1/lab1.scm')).toBe('x')
    expect(await fs.fileExists('labs')).toBe(false)

    await fs.renameFile('labs/week 1/lab1.scm', 'old/lab1.scm')
    await saves.rename('labs/week 1/lab1.scm', 'old/lab1.scm')
    expect((await fs.getFileList()).map((f) => f.name)).toEqual(['old/lab1.scm'])
    expect((await saves.index('old/lab1.scm')).snapshots).toHaveLength(1)

    await fs.deleteFile('old/lab1.scm')
    expect(await fs.getFileList()).toEqual([])
  })
})

test('refuses a new file with the name of a folder, or in a file (#570)', async () => {
  const fs = ServerFileSystem.create(SCRATCH_URL)
  await fs.saveFile('labs/lab1.scm', '1')
  // Not known before the first listing, and then the server takes the file.
  await fs.getFileList()
  await expect(fs.saveFile('labs', '1')).rejects.toThrow('There is a folder called labs')
  await expect(fs.saveBytes('labs/lab1.scm/a.png', new Uint8Array([1])))
    .rejects.toThrow('labs/lab1.scm is a file, not a folder')
  await fs.saveFile('labs/lab1.scm', '2')
  expect((await fs.getFileList()).map((f) => f.name)).toEqual(['labs/lab1.scm'])
})

describe('fileExists stays off the network', () => {
  // src/fs/opfs.ts documents fileExists as a hot path: module resolution,
  // import steps, and the `file-exists?` primitive a student can call in a
  // loop. A request per call would make an ordinary loop visibly slow.

  test('a warm cache answers without any request', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.saveFile('a.scm', 'x')
    await fs.fileExists('a.scm')
    seen = []

    for (let i = 0; i < 20; i++) {
      expect(await fs.fileExists('a.scm')).toBe(true)
      expect(await fs.fileExists('nope.scm')).toBe(false)
    }

    expect(requestCount()).toBe(0)
  })

  test('concurrent cold lookups collapse into one request', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await stores.files.write(SCRATCH, 'a.scm', bytes('x'))

    const answers = await Promise.all([
      fs.fileExists('a.scm'),
      fs.fileExists('b.scm'),
      fs.fileExists('a.scm'),
    ])

    expect(answers).toEqual([true, false, true])
    expect(requestCount()).toBe(1)
  })

  test('a file saved through this instance is visible immediately', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.fileExists('anything')
    seen = []

    await fs.saveFile('fresh.scm', 'x')

    // A program that writes a file and then asks whether it exists must get
    // the right answer, and must not pay a listing request to find out.
    expect(await fs.fileExists('fresh.scm')).toBe(true)
    expect(requestCount()).toBe(1)
  })

  test('a file deleted through this instance disappears immediately', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.saveFile('a.scm', 'x')
    await fs.fileExists('a.scm')

    await fs.deleteFile('a.scm')
    expect(await fs.fileExists('a.scm')).toBe(false)
  })

  test('a rename moves the name in the cache both ways', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.saveFile('old.scm', 'x')
    await fs.fileExists('old.scm')

    await fs.renameFile('old.scm', 'new.scm')

    expect(await fs.fileExists('old.scm')).toBe(false)
    expect(await fs.fileExists('new.scm')).toBe(true)
  })

  test('another device\'s change shows up at the next listing', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.fileExists('elsewhere.scm')

    // Something outside this tab writes a file.
    await stores.files.write(SCRATCH, 'elsewhere.scm', bytes('x'))

    expect(await fs.fileExists('elsewhere.scm')).toBe(false)
    await fs.getFileList()
    expect(await fs.fileExists('elsewhere.scm')).toBe(true)
  })
})

describe('failures surface rather than corrupt', () => {
  test('a missing file throws instead of returning an error page', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)

    await expect(fs.loadFile('ghost.scm')).rejects.toThrow(/404/)
  })

  // Typed rather than propagated raw: `fetch` rejects with a bare TypeError
  // for an unreachable server, which the IDE cannot tell from a programming
  // mistake -- and the two call for opposite responses (#357).
  test('an unreachable server raises ServerUnreachableError', async () => {
    vi.stubGlobal('fetch', () =>
      Promise.reject(new TypeError('Failed to fetch')),
    )
    const fs = ServerFileSystem.create(SCRATCH_URL)

    await expect(fs.getFileList()).rejects.toThrow(ServerUnreachableError)
  })

  test('a malformed listing throws rather than yielding junk entries', async () => {
    vi.stubGlobal('fetch', () =>
      Promise.resolve({
        ok: true,
        status: 200,
        statusText: '',
        json: () => Promise.resolve({ nonsense: true }),
      } as Response),
    )
    const fs = ServerFileSystem.create(SCRATCH_URL)

    await expect(fs.getFileList()).rejects.toThrow(/malformed/)
  })

  /** Answers every request with `status`, as a proxy or a sick server would. */
  function respondWithStatus(status: number): void {
    vi.stubGlobal('fetch', () =>
      Promise.resolve({
        ok: false,
        status,
        statusText: '',
        json: () => Promise.resolve({ error: 'nope' }),
      } as Response),
    )
  }

  // None of these is the server giving an answer about files, and the IDE has
  // to read them the same way its heartbeat does (src/app/web/connectivity.ts
  // marks any non-ok probe offline). Two layers disagreeing would put an
  // undismissable error over an editor whose sidebar reads "offline".
  //
  // 502 in particular is what every deploy looks like from the browser: Caddy
  // keeps serving while the API container is replaced.
  test.each([502, 503, 504])(
    'a %i is treated as the server being out of reach',
    async (status) => {
      respondWithStatus(status)
      const fs = ServerFileSystem.create(SCRATCH_URL)

      await expect(fs.getFileList()).rejects.toThrow(ServerUnreachableError)
    },
  )

  // Deliberately not converted: the server answered, and something is wrong
  // with it. Calling that "offline" would hide a real fault behind a message
  // saying to check your connection.
  test('a 500 stays a fault rather than becoming an outage', async () => {
    respondWithStatus(500)
    const fs = ServerFileSystem.create(SCRATCH_URL)

    await expect(fs.getFileList()).rejects.toThrow(/500/)
  })

  // Others' changes have the IDE list the files at any time, such as while a program
  // makes some (#903).
  test('a listing on its way does not undo what was done here meanwhile', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    await fs.saveFile('old.scm', '')
    await fs.saveFile('from.scm', '')
    await fs.fileExists('old.scm')

    let arrive: () => void = () => undefined
    const isLate = new Promise<void>((resolve) => { arrive = resolve })
    const real = fetch
    vi.stubGlobal('fetch', async (input: string, init?: RequestInit) => {
      const response = await real(input, init)
      if (input.endsWith('/fs/files')) await isLate
      return response
    })
    const listing = fs.getFileList()
    await fs.saveFile('new.scm', '')
    await fs.deleteFile('old.scm')
    await fs.renameFile('from.scm', 'to.scm')
    arrive()
    await listing

    const names = ['new.scm', 'old.scm', 'from.scm', 'to.scm']
    expect(await Promise.all(names.map((name) => fs.fileExists(name))))
      .toEqual([true, false, false, true])
  })

  test('a failed cold lookup does not leave the cache poisoned', async () => {
    const fs = ServerFileSystem.create(SCRATCH_URL)
    vi.stubGlobal('fetch', () =>
      Promise.reject(new TypeError('Failed to fetch')),
    )
    await expect(fs.fileExists('a.scm')).rejects.toThrow(ServerUnreachableError)

    // Once the network returns, the next lookup must retry rather than answer
    // from a cache that was never filled.
    await stores.files.write(SCRATCH, 'a.scm', bytes('x'))
    installFakeServer()
    expect(await fs.fileExists('a.scm')).toBe(true)
  })
})
