import {
  createServer,
  type IncomingHttpHeaders,
  type IncomingMessage,
  type ServerResponse,
} from 'node:http'
import { isIP } from 'node:net'
import { pipeline } from 'node:stream/promises'
import { toNodeHandler } from 'better-auth/node'

import { API_ROOT, route } from './api'
import { AtOnce, type TakeTurn } from './at-once'
import { authHandlerOf, createAuth, type Auth } from './auth'
import { keepClean } from './clean-log'
import { DatabaseCopies } from './database-copies'
import { applySchema, connect } from './db'
import { authBaseUrl, authSecret, extraTrustedOrigins } from './env'
import { EventLog } from './event-log'
import { createLiveChannel, LIVE_SERVER_OPTIONS, type LiveUser } from './live'
import { createLiveDocuments } from './live-documents'
import type { OpenPages } from './mariadb-accounts'
import { mariaDbStores } from './mariadb-stores'
import { OCTET_STREAM, readRequest } from './request-body'
import { memoryStores } from './store'
import { sessionUser } from './session-user'
import type { Stores } from './stores'
import { endIfStuck } from './watchdog'

/** The port to listen on. PORT overrides it wherever this gets deployed. */
const PORT = Number(process.env.PORT ?? 3000)

/** How long a stopping server waits for its requests. Docker allows it 30 s. */
const STOP_WITHIN_MS = 20_000

/** Where BetterAuth's own routes live. `authHandlerOf` answers everything below it. */
const AUTH_ROOT = '/api/auth'

/**
 * The id every request is attributed to when the server runs without a
 * database. There is no sign-in then, so there is one user, and saying so
 * explicitly beats scattering "if unauthenticated" through the stores.
 */
const STUB_USER_ID = 'stub-user'

/**
 * Chooses storage from the environment.
 *
 * With `DATABASE_URL` the server is the real thing: MariaDB, and BetterAuth
 * sessions deciding whose files a request sees. Without it, everything is in
 * memory and unauthenticated -- convenient for working on the front end, and
 * ruinous if it ever happened in production by accident. So it is not a silent
 * fallback: a server with no database refuses to start unless `SCAMPER_STUB=1`
 * says that is what was wanted.
 *
 * @param signedOut as for `mariaDbStores`
 */
async function configure(
  signedOut: OpenPages['signedOut'],
): Promise<{ stores: Stores; auth: Auth | null }> {
  const url = process.env.DATABASE_URL

  if (url === undefined || url === '') {
    if (process.env.SCAMPER_STUB !== '1') {
      throw new Error(
        'DATABASE_URL is not set, so there is nowhere to keep anyone\'s files.\n' +
          'Set it, or set SCAMPER_STUB=1 to run in memory with no sign-in ' +
          '(development only -- every request shares one namespace).',
      )
    }
    return {
      stores: memoryStores([STUB_USER_ID]),
      auth: null,
    }
  }

  await applySchema(url)
  const db = connect(url)
  const log = new EventLog(db.sql)
  log.keepTrimmed()
  const auth = createAuth(
    db.pool,
    authSecret(),
    authBaseUrl(),
    extraTrustedOrigins(),
    log,
  )
  return {
    stores: { ...mariaDbStores(db.sql, auth, signedOut), copies: new DatabaseCopies(url) },
    auth,
  }
}

keepClean(console)

const { stores, auth } = await configure((userId) => live.checkPagesOf(userId))
const authHandler = auth === null ? null : toNodeHandler(authHandlerOf(auth))

/**
 * @returns the id of the user this request is for, or null if it carries no
 *          valid session. Without auth configured there is only one user.
 */
async function userOf(req: IncomingMessage): Promise<string | null> {
  if (auth === null) return STUB_USER_ID

  const user = await sessionUser(auth, req.headers, (error) => {
    console.error('Could not read the session:', error)
  })
  return user?.id ?? null
}

/**
 * @returns whether `host` names a computer rather than a website. Any website can have its
 *          own name lead to the computer of whoever visits it, and would be of the same
 *          origin as a server there.
 */
function isOfComputer(host = ''): boolean {
  if (!URL.canParse(`http://${host}`)) return false
  const { hostname } = new URL(`http://${host}`)
  return hostname === 'localhost' || isIP(hostname.replace(/^\[|\]$/g, '')) !== 0
}

/**
 * @returns whether a page of this site sends these `headers`, as for signing in. A server
 *          without accounts believes only the pages that it is asked for with: otherwise any
 *          website could reach one on the computer of whoever visits it.
 */
async function isFromSite({ origin = '', host }: IncomingHttpHeaders): Promise<boolean> {
  return auth === null
    ? isOfComputer(host) && URL.canParse(origin) && new URL(origin).host === host
    : (await auth.$context).isTrustedOrigin(origin)
}

/** @returns whether a page of this site sends a request, or undefined if it does not say */
async function comesFromSite(headers: IncomingHttpHeaders): Promise<boolean | undefined> {
  if (headers.origin !== undefined) return isFromSite(headers)
  // What a browser says instead with a request that is only to read something.
  const isElsewhere = ['same-site', 'cross-site'].includes(String(headers['sec-fetch-site']))
  return isElsewhere ? false : undefined
}

/** @returns whose session `headers` carry, for a live socket */
async function liveUserOf(headers: IncomingHttpHeaders): Promise<LiveUser> {
  if (auth === null) return { id: STUB_USER_ID, name: STUB_USER_ID }

  let noUser: LiveUser = 'signedOut'
  const user = await sessionUser(auth, headers, (error) => {
    console.error('Could not read the session:', error)
    noUser = 'unavailable'
  }, true)
  return user ?? noUser
}

const atOnce = new AtOnce()

/** Ends what can take long, once the server stops. */
const stopping = new AbortController()

const server = createServer(LIVE_SERVER_OPTIONS, (req, res) => {
  // Once it is stopping. Caddy would go on using a connection that is busy, and
  // the server waits for them all to end.
  if (!server.listening) res.setHeader('Connection', 'close')

  // Every failure below lands here. Without it a rejected promise from any
  // handler -- a dropped database connection, anything BetterAuth throws --
  // becomes an unhandled rejection, which ends the process and takes every
  // other in-flight request with it.
  void atOnce.during(req, res, (takeTurn) => handle(req, res, takeTurn)).catch((error: unknown) => {
    console.error('Request failed:', error)
    if (!res.headersSent) {
      res.writeHead(500, { 'Content-Type': 'application/json' })
      res.end(JSON.stringify({ error: 'Internal server error' }))
    } else {
      res.end()
    }
  })
})

async function handle(
  req: IncomingMessage,
  res: ServerResponse,
  takeTurn: TakeTurn,
): Promise<void> {
  {
    // For an ordinary request `req.url` is a path plus query rather than an
    // absolute URL, so the parser needs a base it otherwise makes no use of.
    const url = new URL(
      req.url ?? '/',
      `http://${req.headers.host ?? 'localhost'}`,
    )
    const method = req.method ?? 'GET'

    if (auth === null && !isOfComputer(req.headers.host)) {
      res.writeHead(403, { 'Content-Type': 'application/json' })
      res.end(JSON.stringify({
        error: 'Without sign-in, this server answers only to localhost or an IP address',
      }))
      return
    }

    // Nothing is served cross-origin -- the static site and this server share a
    // host (see README) -- so no reply carries CORS headers and a preflight is
    // never a request this server should be answering.
    if (method === 'OPTIONS') {
      res.writeHead(405)
      res.end()
      return
    }

    // Which ways in this server offers, so the login form does not show a
    // button that cannot work. Answered without a session, like health --
    // it is asked before anyone has signed in. Handled here rather than in
    // api.ts because it reports how *this process* is configured, which the
    // route layer deliberately knows nothing about.
    if (url.pathname === `${API_ROOT}/auth/methods`) {
      if (method !== 'GET') {
        res.writeHead(405, { 'Content-Type': 'application/json' })
        res.end(JSON.stringify({ error: `Method not allowed: ${method}` }))
        return
      }
      res.writeHead(200, { 'Content-Type': 'application/json' })
      res.end(JSON.stringify({ password: auth !== null }))
      return
    }

    // Signing in and out, and one's own account. This reads the request stream itself,
    // so it has to come before readRequest() below consumes it.
    if (url.pathname.startsWith(`${AUTH_ROOT}/`) || url.pathname === AUTH_ROOT) {
      if (authHandler === null) {
        res.writeHead(404, { 'Content-Type': 'application/json' })
        res.end(JSON.stringify({ error: 'This server has no sign-in' }))
        return
      }
      await authHandler(req, res)
      return
    }

    // Health is the one route that needs no session, and asking for one would
    // defeat the purpose: resolving a session is a database query, so with the
    // database down the probe meant to *detect* that would sit waiting for a
    // connection until the client gave up on it.
    const isHealth = url.pathname === `${API_ROOT}/health`
    const read = await readRequest(
      req, url.pathname, isHealth ? () => Promise.resolve(null) : userOf, takeTurn)
    if (read === 'too many') {
      res.writeHead(429, { 'Content-Type': 'application/json' })
      res.end(JSON.stringify({ error: 'Too many requests at once' }))
      return
    }
    if (read === 'too large') {
      res.writeHead(413, { 'Content-Type': 'application/json' })
      res.end(JSON.stringify({ error: 'That is too large for the server.' }))
      return
    }

    // Some of it is only for whoever is signed in now, such as a new password.
    res.setHeader('Cache-Control', 'no-store')
    const { status, body: reply, bytes, gzip } = await route(
      {
        method,
        path: url.pathname,
        query: url.searchParams,
        body: read.body,
        ifMatch: req.headers['if-match'],
        isFromSite: await comesFromSite(req.headers),
        now: new Date(),
        userId: read.userId,
      },
      stores,
    )

    if (gzip !== undefined) {
      res.writeHead(status, { 'Content-Type': 'application/gzip' })
      // If either breaks off, so does the other, and whoever makes it says why.
      await pipeline(gzip, res, { signal: stopping.signal }).catch(() => undefined)
      // Which Node 24 leaves open if the page was gone before it began.
      gzip.destroy()
      return
    }

    if (bytes !== undefined) {
      // Someone else can have written it (#920), so whoever goes to its address gets a
      // download, and never a page of this site.
      res.writeHead(status, {
        'Content-Type': OCTET_STREAM,
        'Content-Disposition': 'attachment',
        'X-Content-Type-Options': 'nosniff',
      })
      res.end(Buffer.from(bytes))
      return
    }

    if (reply === undefined) {
      res.writeHead(status)
      res.end()
      return
    }

    res.writeHead(status, { 'Content-Type': 'application/json' })
    res.end(JSON.stringify(reply))
  }
}

const documents = createLiveDocuments(stores)
stores.peopleHere = documents.peopleHere
const live = createLiveChannel(server, { isTrusted: isFromSite, userOf: liveUserOf, documents })

// `docker compose` sends this to stop the server. A save that is under way is
// finished first; closing waits for it, and takes no more.
process.on('SIGTERM', () => {
  server.close(() => process.exit(0))
  stopping.abort()
  void live.close()
  setTimeout(() => process.exit(1), STOP_WITHIN_MS)
})

// One request's mistake must not end everyone else's. `handle` catches what it
// awaits; this is for what nothing awaits.
process.on('unhandledRejection', (error) => {
  console.error('Unhandled rejection:', error)
})

// In the container, where Docker starts it again.
if (process.env.NODE_ENV === 'production') endIfStuck()

// Without sign-in, whoever reaches the server may do everything.
server.listen(PORT, auth === null ? '127.0.0.1' : undefined, () => {
  console.log(
    `Scamper server listening on http://localhost:${PORT.toString()}${API_ROOT}`,
  )
  console.log(
    auth === null
      ? 'Storage is the in-memory stub: no sign-in, no persistence, one shared namespace.'
      : 'Storage is MariaDB, and requests need a session.',
  )
  if (auth !== null) {
    // No self-service sign-up and no mail, so say how anyone gets in at all.
    console.log(
      'Sign-in: email + password. Accounts are made with `npm run account -- ' +
        'create <email> <name>`.',
    )
  }
})
