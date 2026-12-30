import { betterAuth, type BetterAuthOptions } from 'better-auth'
import {
  APIError,
  createAuthMiddleware,
  getIP,
  getSessionFromCtx,
  isAPIError,
} from 'better-auth/api'
import { MysqlDialect } from 'kysely'
import type { Pool } from 'mysql2'

import { AccountProblem, goodName, MAX_ADDRESS_LENGTH, withoutQuery } from './accounts'
import { isHttps } from './env'
import type { Log } from './event-log'
import { PasswordTries } from './password-tries'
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
 * `SameSite=None`, and exposure to browsers restricting third-party cookies.
 * Serving both from one origin avoids all of it.
 */
export function createAuth(...settings: Parameters<typeof authOptions>) {
  return betterAuth(authOptions(...settings))
}

/**
 * @param log notes who signs in or fails to, and who changes their name or password
 * @returns how BetterAuth is set up here, for `createAuth` and the tests
 */
export function authOptions(
  pool: Pool,
  secret: string,
  baseURL: string,
  extraOrigins: string[] = [],
  log: Pick<Log, 'note'> = { note: () => Promise.resolve() },
) {
  const tries = new PasswordTries()
  return {
    // Which origins may create a session. BetterAuth defaults this to
    // `[baseURL]`, and refuses anything else with "Invalid origin" -- correct,
    // and the first thing to check when sign-in fails. `extraOrigins`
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
    // The log would show the codes for them, which it lets nobody write: see clean-log.ts.
    logger: { disableColors: true },
    // A browser takes a cookie of such a name only from this very site. Otherwise another one
    // of the same domain could give someone its own session, and have them work in the account
    // of somebody else (#995). It has to be `Secure`, so there is no such name without HTTPS.
    // BetterAuth's own prefix for `Secure` cookies would come before this one.
    ...(isHttps(baseURL) && {
      advanced: {
        cookiePrefix: '__Host-better-auth',
        useSecureCookies: false,
        defaultCookieAttributes: { secure: true },
      },
    }),
    databaseHooks: {
      account: {
        update: {
          before: async ({ password }, ctx) => {
            if (ctx?.path !== '/change-password') return undefined
            await replacePassword(ctx, password)
            // Or BetterAuth would do it as well.
            return false
          },
        },
      },
    },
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
      before: createAuthMiddleware(async (ctx) => {
        // One may change one's name, for which this takes any text, and a picture too.
        if (ctx.path === '/update-user') return { context: { body: { name: nameIn(ctx.body) } } }
        const who = await whoTries(ctx)
        if (who === undefined) return undefined
        // BetterAuth looks at that too, but only after this. Any website could use up the tries
        // of whoever visits it.
        const origin = ctx.headers?.get('origin') ?? null
        if (origin !== null && !ctx.context.isTrustedOrigin(origin)) {
          throw new APIError('FORBIDDEN', { code: 'INVALID_ORIGIN', message: 'Invalid origin' })
        }
        orRefuse('TOO_MANY_REQUESTS', () => { tries.begin(who) })
        return undefined
      }),
      after: createAuthMiddleware(async (ctx) => {
        const { path, context } = ctx
        const body: unknown = ctx.body
        const { returned, session, newSession, adapter, internalAdapter, password } = context
        const who = await whoTries(ctx)
        if (isAPIError(returned)) {
          if (path === '/sign-in/email' && returned.statusCode === 401 && who !== undefined) {
            // It does not wait for that, or this would show which addresses have an account.
            void noteWrong(internalAdapter, log, body as { email: string }, tries.wasWrong(who))
          }
          return
        }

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
        if (who !== undefined) tries.wasRight(who)
      }),
    },
    // Requests are limited by address, which a whole class can share: a campus
    // network often has a single public one.
    rateLimit: {
      // Which BetterAuth does by itself only if NODE_ENV is `production`.
      enabled: true,
      customRules: {
        // As many as BetterAuth allows of anything else, rather than three. The
        // count starts again after ten seconds without a sign-in.
        '/sign-in/email': { window: 10, max: 100 },
        // Three here too, by default, and a class may be told to do this together.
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
  return orRefuse('BAD_REQUEST', () => goodName(name))
}

/**
 * @returns what `work` does
 * @throws APIError with `status` if that is an {@link AccountProblem}
 */
function orRefuse<T>(status: 'BAD_REQUEST' | 'TOO_MANY_REQUESTS', work: () => T): T {
  try {
    return work()
  } catch (error) {
    if (!(error instanceof AccountProblem)) throw error
    throw new APIError(status, { message: error.message })
  }
}

type Asked = Parameters<Parameters<typeof createAuthMiddleware>[0]>[0]

/** @returns who types a password with what is asked, for {@link PasswordTries}, if anyone */
async function whoTries(ctx: Asked): Promise<string | undefined> {
  if (ctx.path === '/sign-in/email') {
    const { email, password } = (ctx.body ?? {}) as { email?: unknown; password?: unknown }
    // There is no account with a longer one, nor is there a reason to remember it.
    if (typeof email !== 'string' || email.length > MAX_ADDRESS_LENGTH) return undefined
    if (typeof password !== 'string') return undefined
    const address = ctx.headers === undefined ? null : getIP(ctx.headers, ctx.context.options)
    return `${email.toLowerCase()} at ${address ?? 'an unknown address'}`
  }
  // Someone else can have found their page open.
  if (ctx.path === '/change-password') return (await getSessionFromCtx(ctx))?.user.id
  return undefined
}

/**
 * Has the new password of someone who changes it, whose hash is `hash`, take the place of the
 * one that they typed. BetterAuth has compared that some time ago, and would also overwrite
 * one that was set since then, by a reset (#999).
 * @throws APIError if theirs is another one by now
 */
async function replacePassword(
  { body, context }: Pick<Asked, 'body' | 'context'>,
  hash: string | null | undefined,
): Promise<void> {
  const { adapter, internalAdapter, session, password } = context
  const { currentPassword } = body as { currentPassword: string }
  const credential = await internalAdapter.findCredentialAccount(session?.user.id ?? '')
  const current = credential?.password ?? ''
  const isRight = await password.verify({ hash: current, password: currentPassword })
  const replaced = isRight && await withoutQuery(() => adapter.updateMany({
    model: 'account',
    where: [
      { field: 'id', value: credential?.id ?? '' },
      { field: 'password', value: current },
    ],
    update: { password: hash, updatedAt: new Date() },
  }))
  if (!replaced) {
    throw new APIError('BAD_REQUEST', { code: 'INVALID_PASSWORD', message: 'Invalid password' })
  }
}

/** Has the log say that a sign-in failed, the first time in a row, the tenth, and so on. */
async function noteWrong(
  accounts: Asked['context']['internalAdapter'],
  log: Pick<Log, 'note'>,
  { email }: { email: string },
  count: number,
): Promise<void> {
  if (!/^10*$/.test(count.toString())) return
  try {
    const found = await accounts.findUserByEmail(email.toLowerCase())
    if (found === null) return
    await log.note({
      kind: 'sign-in-failed', actorId: null, subjectId: found.user.id, detail: count.toString(),
    })
  } catch (error) {
    console.error('Could not note a wrong password:', error)
  }
}
