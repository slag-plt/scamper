import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import * as Connectivity from '../../src/app/web/connectivity'
import { LiveFiles } from '../../src/app/web/live-files'
import { Turns } from '../../src/app/web/turns'
import { setAccount } from '../../src/fs/account'
import { getBackend, getFS, localBackend, serverBackend, setBackend } from '../../src/fs'
import { FlatFileHistory } from '../../src/history/flat-file'
import { ServerHistory } from '../../src/history/server'
import ServerFileSystem from '../../src/fs/server'
import { MockFileSystem } from '../stubs/mock-file-system'
import { NotSignedInError } from '../../src/fs/session'
import { initializeBackend, serverSession } from '../../src/app/web/server-session'

describe('backend pairing', () => {
  // A file system and its history travel together because the wrong pairing
  // fails silently: a server file system with a flat-file history would write
  // `.{filename}.history` blobs into the storage the server itself provides,
  // which is the layout the database replaces.
  test('a local file system gets the flat-file history', () => {
    const fs = new MockFileSystem()
    const backend = localBackend(fs)
    expect(backend.fs).toBe(fs)
    expect(backend.history).toBeInstanceOf(FlatFileHistory)
  })

  test('a server file system gets the server history', () => {
    const backend = serverBackend('/api/v1')
    expect(backend.fs).toBeInstanceOf(ServerFileSystem)
    expect(backend.history).toBeInstanceOf(ServerHistory)
  })

  test('both halves of a server backend talk to the same API root', async () => {
    // Typed as fetch itself, so the recorded calls carry its arguments and the
    // URL below is a real one rather than an index into an empty tuple.
    const fetchMock = vi.fn<typeof fetch>(() =>
      Promise.resolve(new Response(JSON.stringify({ files: [] }), { status: 200 })),
    )
    vi.stubGlobal('fetch', fetchMock)
    try {
      const backend = serverBackend('/api/v1')
      await backend.fs.getFileList()
      await backend.history.list()
      const urls = fetchMock.mock.calls.map(([target]) =>
        target instanceof Request ? target.url : String(target),
      )
      expect(urls).toEqual(['/api/v1/fs/files', '/api/v1/history/files'])
    } finally {
      vi.unstubAllGlobals()
    }
  })
})

describe('choosing a backend at startup', () => {
  afterEach(() => {
    vi.unstubAllGlobals()
  })

  test('leaves local storage alone where no server is advertised', async () => {
    const fs = new MockFileSystem()
    setBackend(localBackend(fs))
    // No /config.json is the ordinary case: `npm run dev`, and every
    // deployment until one is configured.
    vi.stubGlobal('fetch', () => Promise.resolve(new Response('', { status: 404 })))

    await initializeBackend()

    expect(getFS()).toBe(fs)
    expect(serverSession()).toBeNull()
  })

  test('uses a server that offers no sign-in, which is the dev stub', async () => {
    setBackend(localBackend(new MockFileSystem()))
    vi.stubGlobal('fetch', (input: string | URL) => {
      const url = input.toString()
      if (url.endsWith('/config.json')) {
        return Promise.resolve(
          new Response(JSON.stringify({ serverUrl: '/api/v1' }), { status: 200 }),
        )
      }
      // SCAMPER_STUB=1: in memory, one namespace, and nothing to sign in to.
      return Promise.resolve(
        new Response(JSON.stringify({ password: false, microsoft: false }), {
          status: 200,
        }),
      )
    })

    await initializeBackend()

    expect(getFS()).toBeInstanceOf(ServerFileSystem)
  })
})

describe('a page of somebody who is signed in', () => {
  const addresses: string[] = []

  beforeEach(async () => {
    vi.stubGlobal('fetch', vi.fn<typeof fetch>((input) => {
      const url = input instanceof Request ? input.url : String(input)
      const reply = [
        ['/config.json', { serverUrl: '/api/v1' }],
        ['/auth/methods', { password: true }],
        ['/get-session', { session: { id: 's' }, user: { id: 'user 1', name: 'Ada' } }],
        ['/documents', { docId: 'd' }],
      ].find(([path]) => url.endsWith(path as string))?.[1] ?? { files: [] }
      return Promise.resolve(Response.json(reply))
    }))
    vi.stubGlobal('WebSocket', class {
      constructor(url: string) { addresses.push(url) }
      addEventListener() { /* It never opens. */ }
      removeEventListener() { /* So nobody waits for it either. */ }
      close() { /* There is nothing to close. */ }
    })
    await initializeBackend()
  })

  afterEach(() => {
    Connectivity.stop()
    setAccount(null)
    vi.unstubAllGlobals()
  })

  // The browser may have somebody else's session by the time that it asks.
  test('says whose files it shows whenever it asks for some', async () => {
    await getFS().getFileList()
    const [, init] = vi.mocked(fetch).mock.lastCall ?? []
    expect(new Headers(init?.headers).get('Scamper-Account')).toBe('user 1')

    const files = new LiveFiles('/api/v1', getBackend(), () => undefined)
    void files.open('lab.scm', new Turns(), {}).catch(() => undefined)
    await vi.waitFor(() => { expect(addresses).toHaveLength(1) }, { timeout: 5000 })
    expect(new URL(addresses[0]).searchParams.get('account')).toBe('user 1')
    files.close()
  })
})

describe('a session that has ended', () => {
  // 401 is not a fault like the others: the files are fine and the request was
  // well formed. Both clients raise a distinct type so the IDE can offer a
  // sign-in rather than an error screen (see IdeApp's reportError).
  function refuse() {
    vi.stubGlobal('fetch', () =>
      Promise.resolve(new Response('{"error":"Not signed in"}', { status: 401 })),
    )
  }

  afterEach(() => {
    vi.unstubAllGlobals()
  })

  test('is told apart from a failure by the file system', async () => {
    refuse()
    const { fs } = serverBackend('/api/v1')
    await expect(fs.getFileList()).rejects.toThrow(NotSignedInError)
    await expect(fs.loadFile('hello.scm')).rejects.toThrow(NotSignedInError)
    await expect(fs.saveFile('hello.scm', 'x')).rejects.toThrow(NotSignedInError)
  })

  test('is told apart from a failure by the history', async () => {
    refuse()
    const { history } = serverBackend('/api/v1')
    await expect(history.list()).rejects.toThrow(NotSignedInError)
    await expect(history.index('hello.scm')).rejects.toThrow(NotSignedInError)
    // read() treats 404 as "no such snapshot", so it needs its own 401 check
    // rather than falling through to that.
    await expect(history.read('hello.scm', '1')).rejects.toThrow(NotSignedInError)
  })
})
