import { betterAuth, type BetterAuthOptions } from 'better-auth'
import { APIError, createAuthMiddleware, isAPIError } from 'better-auth/api'
import { MysqlDialect } from 'kysely'
import type { Pool } from 'mysql2'

import { AccountProblem, goodName } from './accounts'
import type { Log } from './event-log'
import { readAll } from './request-body'

/** Longer than a sign-in can take. */
const SIGN_IN_MS = 60_000

/**
 * The routes of BetterAuth that the front end asks for (src/app/web/auth-client.ts). It has
 * many more, as for signing up or in with another site, which this server has no use for.
 */
const USED_ROUTES = new Set([
  '/api/auth/get-session',
  '/api/auth/sign-in/email',
  '/api/auth/sign-out',
  '/api/auth/update-user',
  '/api/auth/change-password',
])

/** The largest body that they take, which is an address, a name or two passwords. */
const MAX_BODY_BYTES = 16 * 1024

/**
 * Authentication, and the `user` table everything else is keyed to.
 *
 * Email and password, and nothing else. Two constraints shape this:
 *
 * - **No identity provider.** Institutional SSO is out on compliance grounds,
 *   so Scamper holds the credential itself.
 * - **No mail server.** Every flow that would normally send mail is therefore
 *   unavailable, which rules out self-service sign-up, address verification,
 *   and reset links.
 *
 * So sign-up is off (`disableSignUp`) and there is no reset route: an
 * administrator creates each account and passes the password on out of band,
 * and a forgotten password is another visit to the administrator. See
 * `accounts.ts` and `admin.ts`. This is not a stopgap -- a reset link is only
 * as trustworthy as the mailbox it lands in, and there is no mailbox here.
 * Whoever knows their password can change it themselves, with BetterAuth's own
 * `/change-password`, and everyone their name, with its `/update-user`.
 *
 * The client and this server share an origin -- `web` serves the front end and
 * proxies `/api` here (see docker-compose.yml) -- so the session cookie needs
 * no cross-site handling: `SameSite=Lax` and same-origin are the defaults, and
 * they are correct here. Splitting the two across hosts would mean CORS,
 * `SameSite=None`, an Origin check on the file routes to replace the CSRF
 * protection `Lax` provides for free, and exposure to browsers restricting
 * third-party cookies. Serving both from one origin avoids all of it.
 */
export function createAuth(...settings: Parameters<typeof authOptions>) {
  return betterAuth(authOptions(...settings))
}

/**
 * @param log notes who signs in, and who changes their name or password. Those wait for it.
 * @returns how BetterAuth is set up here, for `createAuth` and the tests
 */
export function authOptions(
  pool: Pool,
  secret: string,
  baseURL: string,
  extraOrigins: string[] = [],
  log: Pick<Log, 'note'> = { note: () => Promise.resolve() },
) {
  return {
    // Which origins may create a session. BetterAuth defaults this to
    // `[baseURL]`, and refuses anything else with "Invalid origin" -- correct,
    // and the first thing to check when sign-in alone fails. `extraOrigins`
    // exists so a server can be reached both through the compose stack and
    // through Vite's dev proxy without editing configuration between them.
    trustedOrigins: [baseURL, ...extraOrigins],
    // Spelled out as a dialect rather than handed the pool directly. Passing a
    // bare mysql2 pool is accepted but broken, still in better-auth 1.7: its
    // adapter builds `new MysqlDialect(pool)` where Kysely wants `new
    // MysqlDialect({ pool })`, so the driver ends up with no pool at all (the
    // Postgres branch beside it does pass `{ pool: db }`). Naming the type here
    // also skips its `instanceof` dialect detection, which is unreliable when a
    // tool brings its own copy of Kysely -- as the migration CLI does.
    database: { dialect: new MysqlDialect({ pool }), type: 'mysql' },
    secret,
    baseURL,
    emailAndPassword: {
      enabled: true,
      // Nobody may create their own account. This is the sign-up gate: with it
      // on, the only way in is an account an administrator made.
      disableSignUp: true,
      // Would need mail to satisfy, and an administrator vouched for the
      // address when creating the account -- `accounts.ts` marks it verified.
      requireEmailVerification: false,
    },
    hooks: {
      // One may change one's name. `/update-user` takes any text for that, and a picture too.
      before: createAuthMiddleware(({ path, body }) => Promise.resolve(
        path === '/update-user' ? { context: { body: { name: nameIn(body) } } } : undefined,
      )),
      after: createAuthMiddleware(async ({ path, body, context }) => {
        const { returned, session, newSession, adapter, internalAdapter, password } = context
        if (isAPIError(returned)) return

        // `session` still has the name from before.
        if (path === '/update-user' && session !== null && newSession !== null) {
          const [{ id, name: before }, { name }] = [session.user, newSession.user]
          if (name !== before) {
            await log.note(
              { kind: 'own-name-changed', actorId: id, subjectId: id, name, detail: before })
          }
        }

        // A new password ends all other sessions, since someone else may know the old one.
        // BetterAuth's `revokeOtherSessions` would replace this session too, and the live
        // connections of this browser's tabs go by its cookie: they would end.
        if (path === '/change-password' && session !== null) {
          const { userId, token } = session.session
          await adapter.deleteMany({
            model: 'session',
            where: [
              { field: 'userId', value: userId },
              { field: 'token', operator: 'ne', value: token },
            ],
          })
          await log.note({ kind: 'own-password-changed', actorId: userId })
        }

        // Neither that nor a reset ends a session that begins only now, with a password that
        // was right a moment ago. So one that changed lately is checked again.
        if (path === '/sign-in/email' && newSession !== null) {
          const { userId, token } = newSession.session
          const credential = await internalAdapter.findCredentialAccount(userId)
          const { password: typed } = body as { password: string }
          if (
            credential != null && Date.now() - credential.updatedAt.getTime() <= SIGN_IN_MS &&
            !(await password.verify({ hash: credential.password ?? '', password: typed }))
          ) {
            await internalAdapter.deleteSession(token)
            throw new APIError('UNAUTHORIZED', { message: 'Invalid email or password' })
          }
          // The session itself is deleted when it ends, and tells nothing after that.
          await log.note({ kind: 'signed-in', actorId: userId })
        }
      }),
    },
    // Requests are limited by address, which a whole class can share: a campus
    // network often has a single public one.
    rateLimit: {
      customRules: {
        // As many as BetterAuth allows of anything else, rather than three. The
        // count starts again after ten seconds without a sign-in.
        '/sign-in/email': { window: 10, max: 100 },
        // Three here too, by default, and a class may be told to do this together.
        // It is no help in guessing a password: signing in allows more tries.
        '/change-password': { window: 10, max: 30 },
        // The IDE asks this on every page load, and takes a refusal for being
        // signed out. The file routes look up the same session, with no limit.
        '/get-session': false,
      },
    },
  } satisfies BetterAuthOptions
}

export type Auth = ReturnType<typeof createAuth>

/**
 * @returns what answers a request below /api/auth. BetterAuth itself would take a body of any
 *          size from anyone, and answer for all of its routes (#977, #991). Which one a request
 *          is for goes by the address that BetterAuth goes by.
 */
export function authHandlerOf({ handler }: Pick<Auth, 'handler'>): Auth['handler'] {
  return async (request) => {
    const { url, method, headers } = request
    const isUsed = USED_ROUTES.has(new URL(url).pathname)
    // Node's streams are iterable, which the browser's types do not say.
    const sent = request.body as AsyncIterable<Uint8Array> | null
    const body = await readAll(sent, isUsed ? MAX_BODY_BYTES : 0)
    if (!isUsed) return new Response(null, { status: 404 })
    if (body === undefined) {
      return Response.json({ message: 'That is too long.' }, { status: 413 })
    }
    return handler(new Request(url, {
      method, headers, body: body.length === 0 ? undefined : body,
    }))
  }
}

/**
 * @param body what someone asks to change about their account
 * @returns the name that they get
 * @throws APIError if it is not only a name, or none that one can have
 */
function nameIn(body: unknown): string {
  const { name, ...others } = (body ?? {}) as Record<string, unknown>
  if (typeof name !== 'string' || Object.keys(others).length > 0) {
    throw new APIError('BAD_REQUEST', { message: 'You can only change your name.' })
  }
  try {
    return goodName(name)
  } catch (error) {
    if (!(error instanceof AccountProblem)) throw error
    throw new APIError('BAD_REQUEST', { message: error.message })
  }
}
