import { ANSWER_TIMEOUT_MS } from './unreachable'

/**
 * Where the deployment says its file server lives, if it has one.
 *
 * This is read at runtime rather than compiled in, and the reason is
 * `scripts/deploy`: it rsyncs each release into its own directory
 * (`scamper.cs.grinnell.edu/3.5.0/`) and `scripts/update-latest` only moves a
 * redirect, so every past release stays reachable at its URL indefinitely. A
 * build-time define -- the way `APP_VERSION` works -- would pin each of those
 * releases to whatever server URL was true on the day it shipped, and none of
 * them will ever be rebuilt.
 */

/** What a deployment publishes about its file server. */
export interface ServerConfig {
  /** Origin + path the API is rooted at, e.g. `https://host/api/v1`. */
  serverUrl: string
}

/**
 * The site-root path the config is fetched from.
 *
 * Deliberately absolute, and deliberately not `public/config.json`: a file in
 * `public/` is copied into each versioned build, so re-pointing the server
 * would mean editing one copy per release. One file at the site root re-points
 * every deployed version at once. The `Caddyfile` answers with it.
 *
 * The tradeoff is that a Scamper served from a subdirectory of some other site
 * would look for the config above itself. Nothing deploys that way today.
 */
export const CONFIG_PATH = '/config.json'

/** @returns true iff `value` has the shape of a `ServerConfig`. */
function isServerConfig(value: unknown): value is ServerConfig {
  return (
    typeof value === 'object' &&
    value !== null &&
    'serverUrl' in value &&
    typeof value.serverUrl === 'string' &&
    value.serverUrl.length > 0
  )
}

/**
 * Reads the deployment's server configuration.
 *
 * No such file, malformed JSON, or a web server that answers 404s with an HTML
 * error page all mean the same thing: this deployment has no file server, so the
 * caller should stay on OPFS. That is the common case (a `npm run dev` checkout has
 * no config at all) and it must stay silent rather than surface as an error to a
 * logged-out student. Without an answer, though, there may well be one.
 *
 * @returns the configuration, null if this deployment has no file server, or
 *          undefined if the site does not say
 */
export async function loadServerConfig(): Promise<ServerConfig | null | undefined> {
  try {
    const response = await fetch(CONFIG_PATH, {
      cache: 'no-store',
      signal: AbortSignal.timeout(ANSWER_TIMEOUT_MS),
    })
    if (response.status >= 500) return undefined
    if (!response.ok) return null

    const parsed: unknown = await response.json()
    return isServerConfig(parsed) ? parsed : null
  } catch (e) {
    return e instanceof SyntaxError ? null : undefined
  }
}
