// The server's configuration, read from the environment in one place so a
// missing value fails at startup with a message naming it, rather than at the
// first request that needed it.

/** @returns `name`'s value, or throws explaining what to set. */
function required(name: string, why: string): string {
  const value = process.env[name]
  if (value === undefined || value === '') {
    throw new Error(`${name} is not set. ${why}`)
  }
  return value
}

/** Where the database lives, e.g. `mysql://scamper:pw@localhost:3306/scamper`. */
export function databaseUrl(): string {
  return required(
    'DATABASE_URL',
    'It names the MariaDB the server stores files in.',
  )
}

/**
 * The key sessions are signed with.
 *
 * No default: a fallback would be a published secret, and anyone holding it
 * could mint a session for any user. Generate one with `openssl rand -base64 32`.
 */
export function authSecret(): string {
  return required(
    'BETTER_AUTH_SECRET',
    'Generate one with `openssl rand -base64 32`.',
  )
}

/**
 * The origin the app is served from, which is also this server's own origin --
 * the two share a host (see docs/server-architecture.md), so this is the one URL both
 * halves answer on.
 */
export function authBaseUrl(): string {
  return required(
    'BETTER_AUTH_URL',
    'It is the origin Scamper is served from, e.g. http://localhost:8080.',
  )
}

export const isHttps = (origin: string) => /^https:/i.test(origin)

/** An origin at which browsers also keep a `Secure` cookie without HTTPS. */
const ON_THIS_COMPUTER = /^http:\/\/(localhost|127\.0\.0\.1|\[::1\])(:|\/|$)/i

/**
 * Further origins that Scamper is used at, beyond `BETTER_AUTH_URL`, comma-separated.
 *
 * Nobody can sign in at any other, and the server does nothing that a page there asks for
 * (#985). A server can have several addresses, and while it is being worked on, it is also
 * reached from Vite's port (`npm run dev -- --mode server`).
 *
 * @returns the extra origins, or an empty list if none are configured
 * @throws if one of them does not go with `BETTER_AUTH_URL`, whose protocol decides how the
 *         session cookie is sent at all of them (#1008). With HTTP it also goes over the network
 *         where anyone can read it, and with HTTPS a browser keeps none at an HTTP address.
 */
export function extraTrustedOrigins(): string[] {
  const origins = (process.env.SCAMPER_TRUSTED_ORIGINS ?? '')
    .split(',')
    .map((origin) => origin.trim())
    .filter((origin) => origin.length > 0)

  const base = authBaseUrl()
  const other = origins.find((origin) =>
    isHttps(origin) !== isHttps(base) && !(isHttps(base) && ON_THIS_COMPUTER.test(origin)))
  if (other !== undefined) {
    throw new Error(
      `BETTER_AUTH_URL is ${base}, but SCAMPER_TRUSTED_ORIGINS has ${other}. ` +
        'Both have to be https://, or both http://. ' +
        'If people use the https:// address, it belongs in BETTER_AUTH_URL, ' +
        'and no http:// one beside it.',
    )
  }
  return origins
}
