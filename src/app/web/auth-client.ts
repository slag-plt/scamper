// Signing in, from the browser's side.
//
// A thin wrapper over BetterAuth's client rather than the client itself, so the
// IDE depends on a few functions instead of a library surface, and so the two
// details that are ours -- where the server is, and which methods it offers --
// live in one place.

import { createAuthClient } from 'better-auth/client'

import { NotSignedInError } from '../../fs/session'
import { ANSWER_TIMEOUT_MS } from '../../fs/unreachable'

/**
 * Which ways in a server offers, as `/api/v1/auth/methods` reports them.
 *
 * One field, and it stays an object rather than a bare boolean because what it
 * answers -- "can anyone sign in to this server, and how?" -- is the kind of
 * question that grows a second answer later.
 */
export interface SignInMethods {
  password: boolean
}

/** The signed-in user, as much of them as the IDE needs. */
export interface SessionUser {
  id: string
  name: string
  email: string
}

/**
 * BetterAuth mounts its routes at `/api/auth`, a sibling of `/api/v1` rather
 * than a child: sessions are not versioned the way the file API is, because a
 * cookie is a cookie. `serverUrl` is `<origin>/api/v1`, so drop the last two
 * segments to find it.
 */
function authBase(serverUrl: string): string {
  const root = serverUrl.replace(/\/+$/, '').replace(/\/api\/v\d+$/, '')
  // Resolved against this page's origin, because `serverUrl` is normally a
  // path -- the server and the static site share a host -- and BetterAuth's
  // client requires an absolute URL.
  return new URL(`${root}/api/auth`, window.location.origin).toString()
}

/** @returns a client for the server the deployment advertises */
export function createClient(serverUrl: string) {
  return createAuthClient({ baseURL: authBase(serverUrl) })
}

export type AuthClient = ReturnType<typeof createClient>

/**
 * @returns the signed-in user, null if nobody is, as after a session has lapsed, or
 *          undefined if the server does not say
 */
export async function currentUser(
  client: AuthClient,
): Promise<SessionUser | null | undefined> {
  try {
    const { data, error } =
      await client.getSession({ fetchOptions: { timeout: ANSWER_TIMEOUT_MS } })
    if (error !== null) return undefined
    if (data === null) return null
    const { id, name, email } = data.user
    return { id, name, email }
  } catch {
    return undefined
  }
}

/**
 * @returns which sign-in methods the server offers, or **null** if it could not
 *          be asked -- unreachable, an error status, or a reply that is not a
 *          list of methods
 *
 * The null matters. "No methods" and "no answer" look alike but mean opposite
 * things: the first is the development stub, which is open and has no accounts,
 * and the second is a server we know nothing about. Collapsing them would put a
 * user onto a file system that answers 401 to everything, with no working way
 * to sign in.
 */
export async function signInMethods(
  serverUrl: string,
): Promise<SignInMethods | null> {
  try {
    const response = await fetch(`${serverUrl.replace(/\/+$/, '')}/auth/methods`, {
      signal: AbortSignal.timeout(ANSWER_TIMEOUT_MS),
    })
    if (!response.ok) return null

    const body: unknown = await response.json()
    if (typeof body !== 'object' || body === null) return null

    const methods = body as Partial<SignInMethods>
    return typeof methods.password === 'boolean'
      ? { password: methods.password }
      : null
  } catch {
    return null
  }
}

const NOT_KEPT =
  'Your password is right, but this browser does not keep you signed in. Please allow ' +
  'cookies for this site, and sign in again.'

/**
 * @returns an error message, or null if the sign-in succeeded
 *
 * A server that cannot be reached is reported as a message like any other
 * refusal: the dialog is already open with the form in it, and it is the right
 * place to say why nothing happened.
 *
 * So is a browser that drops the session, which is in a cookie (#955). If the server does
 * not say whether there is one, the page finds out as it starts over.
 */
export async function signInWithPassword(
  client: AuthClient,
  email: string,
  password: string,
): Promise<string | null> {
  try {
    const { error } = await client.signIn.email({ email, password })
    if (error) return error.message ?? 'Could not sign in.'
    return (await currentUser(client)) === null ? NOT_KEPT : null
  } catch {
    return 'Scamper cannot reach the server. Check your connection and try again.'
  }
}

/**
 * Changes the name of whoever is signed in.
 * @throws if that did not work, with what the server has against the name if it refused it
 */
export async function changeName(client: AuthClient, name: string): Promise<void> {
  const answer = await client.updateUser({
    name,
    fetchOptions: { timeout: ANSWER_TIMEOUT_MS },
  }).catch(() => null)
  if (answer?.error === null) return
  const { status = 0, message } = answer?.error ?? {}
  if (status === 401) throw new NotSignedInError()
  if (status >= 400 && status < 500) {
    throw new Error(message ?? 'Scamper could not change your name.')
  }
  throw new Error('Scamper cannot reach the server. Your name may have changed already: ' +
    'load this page again to see it.')
}

/** Why a password was not changed, as far as is known. */
export interface PasswordProblem {
  message: string
  /** Which of the two was wrong, if one was. */
  field?: 'current' | 'new'
  /** Whether it may have changed all the same, since the server did not say. */
  isUnsure?: boolean
}

/** The fewest characters that a password can have, by BetterAuth. */
const MIN_PASSWORD_LENGTH = 8

/** What to say for the codes that BetterAuth refuses a password with. */
const PASSWORD_PROBLEMS: Partial<Record<string, PasswordProblem>> = {
  INVALID_PASSWORD: { field: 'current', message: 'That is not your current password.' },
  PASSWORD_TOO_SHORT: {
    field: 'new', message: `The new password needs at least ${MIN_PASSWORD_LENGTH} characters.`,
  },
  // Either of the two.
  PASSWORD_TOO_LONG: { message: 'A password can have at most 128 characters.' },
}

/**
 * How long to wait for a new password. The server takes a while for each, on purpose, and
 * a whole class can ask at once.
 */
const PASSWORD_TIMEOUT_MS = 15_000

/** Changes the password of whoever is signed in, which ends their other sessions too. */
export async function changePassword(
  client: AuthClient,
  currentPassword: string,
  newPassword: string,
): Promise<'changed' | 'signed-out' | PasswordProblem> {
  // The server would count that as a wrong password, and have them wait after some.
  const tooShort = PASSWORD_PROBLEMS.PASSWORD_TOO_SHORT
  if (newPassword.length < MIN_PASSWORD_LENGTH && tooShort !== undefined) return tooShort
  const answer = await client.changePassword({
    currentPassword,
    newPassword,
    fetchOptions: { timeout: PASSWORD_TIMEOUT_MS },
  }).catch(() => null)
  if (answer?.error === null) return 'changed'
  const { status = 0, code = '' } = answer?.error ?? {}
  if (status === 401) return 'signed-out'
  if (status === 429) {
    return { message: 'That was too many tries. Wait a minute and try again.' }
  }
  if (status >= 400 && status < 500) {
    return PASSWORD_PROBLEMS[code] ?? { message: 'Scamper could not change your password.' }
  }
  return {
    isUnsure: true,
    message:
      'The server did not answer. Your password may have changed already: try again to ' +
      'find out, or sign in with the new one next time.',
  }
}

/**
 * Ends the session, as far as the server is concerned.
 *
 * A failure is swallowed on purpose: the caller reloads onto local storage
 * either way, and someone signing out on a shared machine has to be able to do
 * it whether or not the network is there. The cookie outliving the request is
 * the cost, and the session it names expires on its own.
 *
 * @returns whether the server has ended the session
 */
export async function signOut(client: AuthClient): Promise<boolean> {
  try {
    const { error } = await client.signOut()
    return error === null
  } catch {
    return false
  }
}
