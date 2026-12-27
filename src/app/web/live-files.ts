import { projectUrl, type Backend } from '../../fs'
import { getAccount } from '../../fs/account'
import { NotSignedInError } from '../../fs/session'
import { fetchServer } from '../../fs/unreachable'
import { movedTo, type Moved } from '../../live/messages'
import type { LiveDocument, LiveOptions, LiveSocket } from './live-document'
import type { Turns } from './turns'

/** How long to wait for a file before saving it as a whole instead. */
export const OPEN_WITHIN_MS = 5000

/** How often to ask for a file whose document is replaced each time. */
const MAX_TRIES = 3

/** The files of a project on the server, edited live over one socket (#902). */
export class LiveFiles {
  private readonly serverUrl: string
  private readonly backend: Backend
  private readonly onSignedOut: () => void
  private socket: LiveSocket | null = null
  /** Whether requests get through but sockets did not, as on some networks. */
  private isCutOff = false

  /**
   * @param serverUrl the API's address, which may be only a path
   * @param backend the same files, as wholes
   * @param onSignedOut called when the session has ended. Nothing is live after that.
   */
  constructor(serverUrl: string, backend: Backend, onSignedOut: () => void) {
    this.serverUrl = serverUrl.replace(/\/+$/, '')
    this.backend = backend
    this.onSignedOut = onSignedOut
    // Not only for the first file: by then there can be a new release, without it.
    void import('./live-document').catch(() => undefined)
  }

  /**
   * Opens a file of text to edit it live.
   * @param turns shared with whatever deletes, renames or replaces files
   * @returns the file with its text, or why not: 'off' if it has to be saved as a
   *          whole, and 'not-a-document' if it can only be looked at
   */
  async open(
    name: string,
    turns: Turns,
    options: LiveOptions,
  ): Promise<LiveDocument | 'off' | 'not-a-document'> {
    for (let tries = 0; tries < MAX_TRIES; tries++) {
      const answer = await this.ask(name)
      if (typeof answer === 'string') return answer
      const file = await this.connect(name, answer.docId, turns, options)
      if (typeof file !== 'string' || file === 'off') return file
    }
    throw new Error('The server keeps replacing it.')
  }

  /**
   * Opens the document `docId` again, which was that of the file `name`, and may have
   * another name now.
   * @returns the file with its text, or why not: 'off' if it has to be saved as a
   *          whole, 'replaced' if there is no such document any more, and otherwise
   *          which project it is in by now
   */
  async connect(
    name: string,
    docId: string,
    turns: Turns,
    options: LiveOptions,
  ): Promise<LiveDocument | 'off' | 'replaced' | Moved> {
    // It goes on trying in the background, and once it gets through, so do we.
    if (this.isCutOff && (this.socket?.status as string) !== 'connected') return 'off'
    const client = await import('./live-document').catch(() => null)
    if (client === null) return 'off'
    this.socket ??= client.openSocket(
      liveUrl(this.serverUrl, { project: this.backend.project?.id }), this.onSignedOut)
    const file = new client.LiveDocument(
      name, docId, this.socket, this.backend, turns, options)
    const how = await within(OPEN_WITHIN_MS, file.ready)
    if (how === 'ready') {
      this.isCutOff = false
      return file
    }
    file.close()
    if (how === 'off') return 'off'
    if (how === 'unavailable') throw new Error('The server cannot open it at the moment.')
    if (how === undefined) {
      // The server takes whole files too, and shows them to whoever has them open.
      this.isCutOff = true
      return 'off'
    }
    return movedTo(how) === null ? 'replaced' : (how as Moved)
  }

  /** Connects again at once, for when the server is known to be back. */
  reconnect(): void {
    if (this.socket?.shouldConnect) void this.socket.connect()
  }

  /** Lets go of the connection. No file may be open any more. */
  close(): void {
    this.socket?.destroy()
    this.socket = null
  }

  private async ask(name: string): Promise<{ docId: string } | 'off' | 'not-a-document'> {
    // An older server does not know the question. If it is the file that is not
    // there, loading it says so.
    return (await documentOf(this.serverUrl, this.backend.project, name)) ?? 'off'
  }
}

/**
 * @param shows the id of the project that the page shows, or of the lab whose files it
 *        watches (#904)
 * @returns the address of the server's live channel for such a page
 */
export function liveUrl(
  serverUrl: string,
  shows: { project: string | undefined } | { lab: string },
): string {
  const url = new URL(`${serverUrl}/live`, window.location.href)
  url.protocol = url.protocol.replace('http', 'ws')
  // Where the server looks for it, since a WebSocket takes no headers.
  const account = getAccount()
  if (account !== null) url.searchParams.set('account', account)
  for (const [what, id] of Object.entries(shows)) {
    if (id !== undefined) url.searchParams.set(what, id)
  }
  return url.href
}

/**
 * Asks for the id of a file's document, which is made if it has none yet.
 * @returns it, or why there is none, or undefined if there is no such file
 */
export async function documentOf(
  serverUrl: string,
  project: { id: string } | undefined,
  name: string,
): Promise<{ docId: string } | 'off' | 'not-a-document' | undefined> {
  const response = await fetchServer(`${projectUrl(serverUrl, project)}/documents`, {
    method: 'POST',
    credentials: 'include',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ name }),
  })
  if (response.status === 401) throw new NotSignedInError()
  if (response.status === 404) return undefined
  if (response.status === 409) {
    const { reason } = (await response.json()) as { reason: string }
    return reason === 'not-a-document' ? reason : 'off'
  }
  if (!response.ok) throw new Error(`The server answered ${response.status}.`)
  return (await response.json()) as { docId: string }
}

/** @returns what `promise` resolves to, or undefined if that takes longer than `ms` */
export async function within<T>(ms: number, promise: Promise<T>): Promise<T | undefined> {
  let timeout: ReturnType<typeof setTimeout> | undefined
  const tooLong = new Promise<undefined>((resolve) => {
    timeout = setTimeout(() => { resolve(undefined) }, ms)
  })
  try {
    return await Promise.race([promise, tooLong])
  } finally {
    clearTimeout(timeout)
  }
}
