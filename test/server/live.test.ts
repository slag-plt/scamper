// @vitest-environment node

// The live channel on a real port, with sockets like a browser's.

import { once } from 'node:events'
import {
  createServer,
  get,
  type IncomingHttpHeaders,
  type IncomingMessage,
  type Server,
} from 'node:http'
import { connect as connectTcp, type AddressInfo } from 'node:net'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { WebSocket, type ClientOptions } from 'ws'

import { createAccount } from '../../server/src/accounts'
import {
  CLOSED,
  createLiveChannel,
  LIVE_PATH,
  LIVE_SERVER_OPTIONS,
  MAX_SOCKETS,
  type LiveChannel,
  type LiveUser,
} from '../../server/src/live'
import { createLiveDocuments } from '../../server/src/live-documents'
import { sessionUser } from '../../server/src/session-user'
import { memoryStores } from '../../server/src/store'
import { memoryAuth, ORIGIN } from './memory-auth'

const BEAT_MS = 40

/** Longer than any test takes. */
const NO_BEAT = 60_000

let server: Server
let live: LiveChannel
let userOf: (headers: IncomingHttpHeaders) => Promise<LiveUser>
let pages: WebSocket[]

/** Starts a server that sees whether its pages are there every `beatMs`. */
async function start(beatMs: number) {
  server = createServer(LIVE_SERVER_OPTIONS, (_, res) => {
    res.end('ok')
  }).listen(0, '127.0.0.1')
  live = createLiveChannel(server, {
    isTrusted: ({ origin }) => Promise.resolve(origin === ORIGIN),
    userOf: (headers) => userOf(headers),
    documents: createLiveDocuments(memoryStores()),
    beatMs,
  })
  await once(server, 'listening')
}

beforeEach(async () => {
  pages = []
  userOf = () => Promise.resolve({ id: 'user-1', name: 'Ada' })
  await start(BEAT_MS)
})

afterEach(() => {
  for (const page of pages) page.terminate()
  // Or it goes on to ask the next test's `userOf` about the pages of this one.
  void live.close()
  server.close()
  vi.restoreAllMocks()
})

const port = () => (server.address() as AddressInfo).port
const address = () => `127.0.0.1:${port().toString()}`

/** @returns how many connections the server has */
const connections = () =>
  new Promise<number>((resolve) => {
    server.getConnections((_, count) => { resolve(count) })
  })

/** Asks for a live socket at `path` by hand, for what no client would do. */
function askByHand(path = LIVE_PATH, origin = ORIGIN) {
  // Half open: it does not close its side when the server does.
  const socket = connectTcp({ port: port(), host: '127.0.0.1', allowHalfOpen: true })
  socket.write(
    `GET ${path} HTTP/1.1\r\nHost: a\r\nConnection: Upgrade\r\nUpgrade: websocket\r\n` +
      `Sec-WebSocket-Version: 13\r\nSec-WebSocket-Key: ${btoa('0123456789abcdef')}\r\n` +
      `Origin: ${origin}\r\n\r\n`,
  )
  return socket
}

/** Makes the next lookups of a session wait, and returns what ends that. */
function holdLookups() {
  let answer: () => void = () => undefined
  const user = new Promise<LiveUser>((resolve) => {
    answer = () => { resolve({ id: 'user-1', name: 'Ada' }) }
  })
  const asked = vi.fn(() => user)
  userOf = asked
  return { asked, answer }
}

/** Connects as a page would, without waiting for it. */
function connect(options: ClientOptions = {}, path = LIVE_PATH): WebSocket {
  const page = new WebSocket(`ws://${address()}${path}`, { origin: ORIGIN, ...options })
  pages.push(page)
  return page
}

/** @returns the code that `page` is closed with */
async function closeCode(page: WebSocket): Promise<number> {
  const [code] = (await once(page, 'close')) as [number]
  return code
}

/** @returns the status that `page` is refused with */
async function refusal(page: WebSocket): Promise<string> {
  const [error] = (await once(page, 'error')) as [Error]
  return error.message
}

const beats = (count: number) =>
  new Promise((resolve) => setTimeout(resolve, count * BEAT_MS))

describe('opening a socket', () => {
  test('a page with a session stays connected', async () => {
    const page = connect()
    await once(page, 'open')
    await beats(5)
    expect(page.readyState).toBe(WebSocket.OPEN)
  })

  // As in the header of its requests, which a WebSocket does not take.
  test('a page can say in the address whose files it shows', async () => {
    const asked = vi.fn(userOf)
    userOf = asked
    await once(connect({}, `${LIVE_PATH}?account=user%201`), 'open')
    await beats(2)
    const accounts = asked.mock.calls.map(([headers]) => headers['scamper-account'])
    expect(accounts.length).toBeGreaterThan(1)
    expect(new Set(accounts)).toEqual(new Set(['user 1']))
  })

  test('a page without one is told so', async () => {
    userOf = () => Promise.resolve('signedOut')
    expect(await closeCode(connect())).toBe(CLOSED.signedOut)
  })

  test('a page is told that the database is away, not that it is signed out', async () => {
    userOf = () => Promise.resolve('unavailable')
    expect(await closeCode(connect())).toBe(CLOSED.unavailable)
  })

  test.each(['https://elsewhere.example', 'null', undefined])(
    'a page on another site is refused (%s)',
    async (origin) => {
      const asked = vi.fn(userOf)
      userOf = asked
      expect(await refusal(connect({ origin }))).toContain('403')
      expect(asked).not.toHaveBeenCalled()
    },
  )

  test('any other request that offers to upgrade is answered as usual', async () => {
    expect(await refusal(connect({}, '/api/v1/health'))).toContain('200')
    for (const [path, upgrade] of [['/api/v1/health', 'h2c'], [LIVE_PATH, 'h2c']]) {
      const offer = get(`http://${address()}${path}`, {
        headers: { Connection: 'Upgrade', Upgrade: upgrade },
      })
      const [response] = (await once(offer, 'response')) as [IncomingMessage]
      expect(response.statusCode).toBe(200)
      response.resume()
    }
  })

  test('a failure closes that socket and not the server', async () => {
    const logged = vi.spyOn(console, 'error').mockReturnValue()
    userOf = () => Promise.reject(new Error('a bug'))
    await refusal(connect())
    expect(logged).toHaveBeenCalled()

    userOf = () => Promise.resolve({ id: 'user-1', name: 'Ada' })
    await once(connect(), 'open')
  })
})

describe('a request that no browser makes', () => {
  // The first one ended the process, session or not (`new URL` fails on it).
  test.each(['//[/../api/x', '//a%20b/../api/x', '//', '*'])('for %s', async (path) => {
    const socket = askByHand(path)
    await once(socket, 'data')
    socket.destroy()
    await once(connect(), 'open')
  })

  test('a client that is refused and stays is let go of', async () => {
    const socket = askByHand(LIVE_PATH, 'https://elsewhere.example')
    socket.resume()
    await once(socket, 'end')
    const stopped = once(server, 'close')
    server.close()
    await stopped
    socket.destroy()
  })

  test('a client that breaks off during the lookup costs only its own socket', async () => {
    const { asked, answer } = holdLookups()
    const socket = askByHand()
    await vi.waitFor(() => { expect(asked).toHaveBeenCalled() })
    socket.resetAndDestroy()
    await beats(1)
    answer()
    await once(connect(), 'open')
  })
})

describe('a socket that the server closes', () => {
  /** @returns after how long the server lets go of a client that does not answer */
  async function timeToEnd(open: () => Promise<void>): Promise<number> {
    const socket = askByHand()
    socket.resume()
    await once(socket, 'data')
    await open()
    const from = Date.now()
    await once(socket, 'end')
    socket.destroy()
    return Date.now() - from
  }

  test('is gone a second later, whatever its page does', async () => {
    expect(await timeToEnd(async () => {
      userOf = () => Promise.resolve('signedOut')
      await live.checkPagesOf('user-1')
    })).toBeLessThan(1500)
    // That one was refused.
    expect(await timeToEnd(() => Promise.resolve())).toBeLessThan(1500)
  })
})

describe('one person', () => {
  test('has only so many sockets', async () => {
    userOf = ({ cookie = '' }) => Promise.resolve({ id: cookie, name: cookie })
    const open = (cookie: string) => connect({ headers: { cookie } })
    const theirs = Array.from({ length: MAX_SOCKETS }, () => open('ada'))
    await Promise.all(theirs.map((page) => once(page, 'open')))
    expect(await closeCode(open('ada'))).toBe(CLOSED.unavailable)
    expect(theirs.every(({ readyState }) => readyState === WebSocket.OPEN)).toBe(true)

    const ben = open('ben')
    await once(ben, 'open')
    await beats(2)
    expect(ben.readyState).toBe(WebSocket.OPEN)

    theirs[0].close()
    await once(theirs[0], 'close')
    const again = open('ada')
    await once(again, 'open')
    await beats(2)
    expect(again.readyState).toBe(WebSocket.OPEN)
  })
})

describe('an open socket', () => {
  test('is closed when its session ends', async () => {
    const page = connect()
    await once(page, 'open')
    userOf = () => Promise.resolve('signedOut')
    expect(await closeCode(page)).toBe(CLOSED.signedOut)
  })

  test('is closed at once when the server ends its session', async () => {
    void live.close()
    server.close()
    await start(NO_BEAT)
    userOf = ({ cookie = '' }) => Promise.resolve({ id: cookie, name: cookie })
    const [ada, ben] = ['ada', 'ben'].map((cookie) => connect({ headers: { cookie } }))
    await Promise.all([once(ada, 'open'), once(ben, 'open')])
    // Hers has not ended, as when an administrator has made her an instructor.
    await live.checkPagesOf('ada')
    expect(ada.readyState).toBe(WebSocket.OPEN)

    const asked = vi.fn(() => Promise.resolve('signedOut' as const))
    userOf = asked
    const closed = closeCode(ada)
    await live.checkPagesOf('ada')
    expect(await closed).toBe(CLOSED.signedOut)
    expect(asked).toHaveBeenCalledOnce()
    expect(ben.readyState).toBe(WebSocket.OPEN)
  })

  test('stays while the database is away', async () => {
    const page = connect()
    await once(page, 'open')
    userOf = () => Promise.resolve('unavailable')
    await beats(4)
    expect(page.readyState).toBe(WebSocket.OPEN)
  })

  test('is not checked again before the last answer, nor once it is closed', async () => {
    const page = connect()
    await once(page, 'open')
    const { asked, answer } = holdLookups()
    await beats(5)
    expect(asked).toHaveBeenCalledOnce()
    answer()
    await vi.waitFor(() => { expect(asked.mock.calls.length).toBeGreaterThan(1) })

    page.close()
    await vi.waitFor(async () => { expect(await connections()).toBe(0) }, { interval: 2 })
    asked.mockClear()
    await beats(3)
    expect(asked).not.toHaveBeenCalled()
  })

  test('is dropped when the page no longer answers', async () => {
    const page = connect({ autoPong: false })
    await once(page, 'open')
    expect(await closeCode(page)).toBe(1006)
  })

  test('is closed by a message that is too large, and only that one', async () => {
    vi.spyOn(console, 'error').mockReturnValue()
    const [page, other] = [connect(), connect()]
    await Promise.all([once(page, 'open'), once(other, 'open')])
    page.send(new Uint8Array(9 * 1024 * 1024))
    expect(await closeCode(page)).toBe(1009)
    await beats(2)
    expect(other.readyState).toBe(WebSocket.OPEN)
  })
})

test('closing the channel closes every socket, also of a page that hangs', async () => {
  server.close()
  await start(NO_BEAT)
  const [page, hanging] = [connect(), connect()]
  await Promise.all([once(page, 'open'), once(hanging, 'open')])
  hanging.pause()

  const stopped = once(server, 'close')
  server.close()
  void live.close()
  expect(await closeCode(page)).toBe(CLOSED.stopping)
  await stopped
})

test('a socket asked for just before the server stops does not open', async () => {
  const { asked, answer } = holdLookups()
  const page = connect()
  const refused = refusal(page)
  await vi.waitFor(() => { expect(asked).toHaveBeenCalled() })
  const stopped = once(server, 'close')
  server.close()
  void live.close()
  answer()
  expect(await refused).toContain('503')
  await stopped
})

describe('watching a session', () => {
  /** @returns the headers of someone signed in, and their session as stored */
  async function signIn() {
    const { auth, tables } = memoryAuth()
    const { email, password } = await createAccount(auth, 'ada@example.edu', 'Ada')
    const { headers } = await auth.api.signInEmail({
      body: { email, password },
      returnHeaders: true,
    })
    const [session] = tables.session as { expiresAt: Date }[]
    const cookies = headers.getSetCookie().map((cookie) => cookie.split(';')[0])
    return { auth, session, headers: { cookie: cookies.join('; ') } }
  }

  test('does not put off its end, as using it does', async () => {
    const { auth, session, headers } = await signIn()
    const soon = new Date(Date.now() + 60 * 60 * 1000)
    session.expiresAt = soon

    expect(await sessionUser(auth, headers, undefined, true)).not.toBeNull()
    expect(session.expiresAt).toEqual(soon)
    expect(await sessionUser(auth, headers)).not.toBeNull()
    expect(session.expiresAt.getTime()).toBeGreaterThan(soon.getTime())
  })
})
