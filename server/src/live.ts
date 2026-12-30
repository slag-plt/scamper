// The live channel: a WebSocket from each page of the IDE, over which it edits its
// files together with every other page that has them open (#902).
//
// This is about who may have one: only pages of this site, with a session, and for
// as long as that lasts. What goes over it is in `live-documents.ts`.

import type {
  IncomingHttpHeaders,
  IncomingMessage,
  Server,
  ServerOptions,
} from 'node:http'
import type { Duplex } from 'node:stream'
import { WebSocketServer, type WebSocket } from 'ws'

import { API_ROOT } from './api'
import type { LiveDocuments } from './live-documents'
import type { User } from './people'

export const LIVE_PATH = `${API_ROOT}/live`

/** Why the server closes a socket, for the page to act on. */
export const CLOSED = {
  /** No session, or not any more. */
  signedOut: 4401,
  /** It cannot be told, since the database does not answer. */
  unavailable: 4503,
  /** The server is stopping. The standard's own code for it. */
  stopping: 1012,
} as const

/**
 * Enough for any text that a file can have, in one paste (`MAX_LENGTH`, of up to 3 bytes
 * each). A socket that sends more is closed.
 */
const MAX_MESSAGE_BYTES = 8 * 1024 * 1024

/**
 * How often to see whether a page is still there, and may be. Proxies commonly close a
 * connection on which nothing was said for a minute.
 */
const BEAT_MS = 30_000

/** How long a page gets to answer once the server closes its socket. */
const CLOSE_WITHIN_MS = 1000

/** The most sockets for one person. Each of their pages has one. */
export const MAX_SOCKETS = 50

/** What there is to a socket. */
interface Session {
  /** What the page sent along to connect, which its session goes by. */
  headers: IncomingHttpHeaders
  userId: string
  /** Has nothing more taken from it. */
  leave: () => void
}

interface LiveOptions {
  /** @returns whether a page may connect, going by the headers it sent */
  isTrusted: (headers: IncomingHttpHeaders) => Promise<boolean>
  /** @returns whose session `headers` carry, or why there is none */
  userOf: (headers: IncomingHttpHeaders) => Promise<LiveUser>
  documents: LiveDocuments
  /** Overrides {@link BEAT_MS}, for the tests. */
  beatMs?: number
}

export type LiveUser = User | 'signedOut' | 'unavailable'

export interface LiveChannel {
  /**
   * Closes the sockets of `userId` whose session has ended, which would otherwise take until
   * the next beat. It does not fail: what goes wrong is left to that.
   */
  checkPagesOf: (userId: string) => Promise<void>
  /** Stores every open file, then closes every socket. `server.close` waits for them. */
  close: () => Promise<void>
}

/**
 * What to make the server with, so that only a live socket is an upgrade. Any
 * other request is answered as usual: a client may offer to go on with HTTP/2,
 * say, and has to get what it asked for all the same.
 *
 * Nothing catches what this throws, and then the process ends. So the address is
 * not parsed, which can fail on one that was made up.
 */
export const LIVE_SERVER_OPTIONS: ServerOptions & {
  // Not in @types/node yet.
  shouldUpgradeCallback: (request: IncomingMessage) => boolean
} = {
  shouldUpgradeCallback: ({ url, headers }) =>
    url?.split('?')[0] === LIVE_PATH &&
    headers.upgrade?.toLowerCase() === 'websocket',
}

/** Takes the WebSockets that `server` is asked for. */
export function createLiveChannel(
  server: Server,
  { isTrusted, userOf, documents, beatMs = BEAT_MS }: LiveOptions,
): LiveChannel {
  const sockets = new WebSocketServer({
    noServer: true,
    maxPayload: MAX_MESSAGE_BYTES,
  })
  /** For those that are only told why they are closed, so nothing they send is kept. */
  const refusals = new WebSocketServer({ noServer: true, maxPayload: 1 })
  const sessions = new Map<WebSocket, Session>()

  async function upgrade(request: IncomingMessage, socket: Duplex, head: Buffer) {
    // A browser sends the cookie along from any page on a host beside this one,
    // and unlike with a request, that page could read what comes back.
    if (!(await isTrusted(request.headers))) {
      refuse(socket, '403 Forbidden')
      return
    }

    const headers = headersOf(request)
    const user = await userOf(headers)
    // Asked only now, since the server can have been stopped meanwhile. It waits
    // for every socket that it does not close then.
    if (!server.listening) {
      refuse(socket, '503 Service Unavailable')
      return
    }
    // Said by closing a socket rather than by refusing one, since a page is not
    // told why it was refused.
    if (typeof user === 'string' || isFull(user)) {
      refusals.handleUpgrade(request, socket, head, (ws) => {
        // Such as that it sent something all the same.
        ws.on('error', () => undefined)
        close(ws, typeof user === 'string' ? user : 'unavailable')
      })
      return
    }
    sockets.handleUpgrade(request, socket, head, (ws) => {
      ws.on('error', (error) => {
        console.error('Live socket failed:', error)
      })
      const leave = documents.connect(ws, socket, {
        user,
        projectId: asked(request, 'project'),
        labId: asked(request, 'lab'),
      })
      watch(ws)
      sessions.set(ws, { headers, userId: user.id, leave })
    })
  }

  /** @returns whether someone has as many sockets as they may */
  const isFull = ({ id }: User) =>
    [...sessions.values()].filter(({ userId }) => userId === id).length >= MAX_SOCKETS

  /** Closes `ws` once the page no longer answers. */
  function watch(ws: WebSocket) {
    let answered = true
    ws.on('pong', () => {
      answered = true
    })
    const timer = setInterval(() => {
      if (!answered) {
        ws.terminate()
        return
      }
      answered = false
      ws.ping()
    }, beatMs)
    ws.on('close', () => {
      clearInterval(timer)
      sessions.delete(ws)
    })
  }

  /**
   * Closes every socket whose session has ended: those of `of`, or everyone's. It asks about
   * one after the other: all at once, they would hold up everything else while the database
   * hangs.
   */
  async function checkSessions(of?: string) {
    for (const [ws, { headers, userId, leave }] of sessions) {
      if (of !== undefined && of !== userId) continue
      try {
        // While the database does not answer, whoever is here may stay.
        if ((await userOf(headers)) === 'signedOut') {
          // First, or its page would be told that its files have ended.
          close(ws, 'signedOut')
          leave()
        }
      } catch (error) {
        console.error('Could not check a live socket:', error)
      }
    }
  }

  /** Does that, and closes every file that a page may not have open any more. */
  async function checkPages() {
    await checkSessions()
    await documents.checkAccess()
  }

  let isChecking = false
  const checking = setInterval(() => {
    if (isChecking) return
    isChecking = true
    void checkPages().finally(() => {
      isChecking = false
    })
  }, beatMs).unref()

  server.on('upgrade', (request, socket, head) => {
    // Nobody listens for these until it is a WebSocket, and one that nobody
    // listens for ends the process.
    socket.on('error', () => {
      socket.destroy()
    })
    upgrade(request, socket, head).catch((error: unknown) => {
      console.error('Could not open a live socket:', error)
      socket.destroy()
    })
  })

  return {
    checkPagesOf: checkSessions,

    async close() {
      clearInterval(checking)
      await documents.stop()
      for (const ws of sockets.clients) close(ws, 'stopping')
    },
  }
}

/** Closes `ws`, whether or not its page answers: it could go on sending otherwise. */
function close(ws: WebSocket, why: keyof typeof CLOSED): void {
  ws.close(CLOSED[why], why)
  setTimeout(() => { ws.terminate() }, CLOSE_WITHIN_MS)
}

/**
 * @returns the headers of `request`, with the one that says whose files the page
 * shows. A browser sends no such header here, so it is in the address.
 */
function headersOf(request: IncomingMessage): IncomingHttpHeaders {
  const { headers } = request
  const account = asked(request, 'account')
  return account === undefined ? headers : { ...headers, 'scamper-account': account }
}

/** @returns what the address of `request` has for `key`, if anything */
function asked({ url }: IncomingMessage, key: string): string | undefined {
  return new URLSearchParams(url?.split('?')[1]).get(key) ?? undefined
}

function refuse(socket: Duplex, status: string): void {
  // Or it stays half open for as long as the client likes.
  socket.once('finish', () => socket.destroy())
  socket.end(`HTTP/1.1 ${status}\r\nConnection: close\r\nContent-Length: 0\r\n\r\n`)
}
