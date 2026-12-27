import * as FS from '../../fs'
import { setAccount } from '../../fs/account'
import { BROWSER_SCRATCH, BrowserProjects } from '../../fs/browser-projects'
import { loadServerConfig } from '../../fs/config'
import { ServerProjects } from '../../fs/server-projects'
import { ServerUnreachableError } from '../../fs/unreachable'
import * as Connectivity from './connectivity'
import { addressWith, openPageProject, projectInAddress } from './page-project'
import {
  createClient,
  currentUser,
  signInMethods,
  type AuthClient,
  type SessionUser,
  type SignInMethods,
} from './auth-client'

/**
 * What this deployment offers, once startup has looked.
 *
 * Absent means there is no file server at all -- no `/config.json` -- which is
 * an ordinary `npm run dev` checkout and every deployment until one is
 * configured. The IDE then behaves exactly as it always has.
 */
export interface ServerSession {
  client: AuthClient
  methods: SignInMethods
  /** Null when a server exists but nobody is signed in to it. */
  user: SessionUser | null
}

let session: ServerSession | null = null
let filesOnServer = false

/** @returns the server this deployment uses, or null if it has none */
export function serverSession(): ServerSession | null {
  return session
}

/**
 * @returns true iff this tab's files live on the server rather than in the
 *          browser
 *
 * Not the same question as "is there a server": a signed-out user on a
 * server-backed deployment still keeps their files locally, so losing the
 * server costs them nothing and nothing should be blocked on their behalf.
 */
export function usesServerFiles(): boolean {
  return filesOnServer
}

/** How long to wait before asking a server again that did not answer. */
const RETRY_MS = 3000

/** The same before the second try, if the files in this browser are shown after that. */
const RETRY_ONCE_MS = 500

/**
 * Picks the project whose files the page shows, before the app mounts.
 *
 * Signing in is what moves a user's files onto the server; a configured server
 * on its own only means there is one to sign in to. So the rule is:
 *
 * - no `/config.json`      -> a project in this browser, as ever
 * - server, not signed in  -> a project in this browser, and offer to sign in
 * - server, signed in      -> one of that user's projects on the server
 *
 * Without an answer, nobody knows which of these it is. The files in this browser will do
 * then, unless the page's address has a project that is not here. The server is asked twice
 * before that, unless the address has the browser's Scratch. A request can get lost, as when
 * a laptop changes networks, and someone who is signed in would not find their files.
 *
 * @param sayAway called once if that page has to wait for the server, with whether this
 *        browser can have files to show instead
 * @returns whether there is a project to show, or else the one in the address is not here
 */
export async function initializeBackend(
  sayAway: (hasStorage: boolean) => void = () => undefined,
): Promise<boolean> {
  const onServer = await openOnServer(sayAway)
  filesOnServer = onServer !== undefined
  const opened = onServer ?? (await openPageProject(new BrowserProjects()))
  if (opened === 'missing') return false
  FS.setBackend(opened)
  return true
}

/** @returns the project that the page shows, or undefined if it is not on the server */
async function openOnServer(
  sayAway: (hasStorage: boolean) => void,
): Promise<FS.Backend | 'missing' | undefined> {
  const asked = projectInAddress()
  let hasFiles = false
  let hasSaidAway = false
  for (let tries = 0; ; tries++) {
    try {
      const projects = await serverProjects()
      hasFiles = projects !== undefined
      return projects && (await openPageProject(projects))
    } catch (e) {
      const isHere = await isInBrowser(asked)
      const browserWillDo = isHere && !hasFiles
      // The first is what the page offers while it waits, so it must not wait again.
      if ((isHere && asked === BROWSER_SCRATCH) || (browserWillDo && tries > 0)) {
        setAccount(null)
        if (session !== null) session = { ...session, user: null }
        return undefined
      }
      console.warn('Could not open the project:', e)
      if (!browserWillDo && !hasSaidAway) {
        hasSaidAway = true
        sayAway(await isInBrowser(null))
      }
      const delay = browserWillDo ? RETRY_ONCE_MS : RETRY_MS
      await new Promise((resolve) => setTimeout(resolve, delay))
    }
  }
}

/**
 * @returns the projects of whoever is signed in, or undefined if nobody is, or if there
 *          is no server to sign in to
 * @throws ServerUnreachableError if there is no telling
 */
export async function serverProjects(): Promise<FS.Projects | undefined> {
  const config = await loadServerConfig()
  if (config === null) return undefined
  if (config === undefined) throw new ServerUnreachableError()
  const { serverUrl } = config
  return (await connect(serverUrl)) ? new ServerProjects(serverUrl) : undefined
}

/**
 * Finds out who is signed in to the server.
 *
 * The exception is a server reporting *no* sign-in methods, which is the
 * in-memory development stub (`SCAMPER_STUB=1`): it has no accounts, so there
 * is nothing to sign in to and its one namespace is used directly. A real
 * server cannot be in that state -- it refuses to start without a database.
 *
 * @returns whether the user's files are on the server
 * @throws ServerUnreachableError if it does not say
 */
async function connect(serverUrl: string): Promise<boolean> {
  const methods = await signInMethods(serverUrl)
  // It did not answer, or with something that is not a list of sign-in methods.
  if (methods === null) throw new ServerUnreachableError()

  const client = createClient(serverUrl)
  session = { client, methods, user: null }

  // The server answered once, so it is worth watching from here on: a heartbeat
  // is how the IDE knows it has gone away without waiting for a save to fail.
  // Started for a signed-out user too, since signing in needs it as much as
  // saving does.
  Connectivity.start(serverUrl)
  if (!methods.password) return true

  const user = await currentUser(client)
  if (user === undefined) throw new ServerUnreachableError()
  setAccount(user?.id ?? null)
  session = { client, methods, user }
  return user !== null
}

/** @returns whether this browser has the project `id`, or any if that is null */
export async function isInBrowser(id: string | null): Promise<boolean> {
  // Scratch is there wherever a browser keeps files.
  const found = await new BrowserProjects().open(id ?? BROWSER_SCRATCH).catch(() => undefined)
  return found !== undefined
}

/**
 * Restarts the app after the signed-in user changes.
 *
 * A reload rather than swapping the backend in place. Switching mid-session
 * would have to reconcile an open file, an autosave timer, and a file drawer
 * that all belong to the storage being replaced -- and it happens twice in a
 * session at most, on a deliberate click. Starting over is both simpler and
 * harder to get wrong.
 *
 * @param keepsProject whether to open the project in the address again. Otherwise it is
 *        the one that whoever is signed in then has used last.
 */
export function restart(keepsProject = false): void {
  if (keepsProject) window.location.reload()
  else window.location.assign(addressWith(null))
}
