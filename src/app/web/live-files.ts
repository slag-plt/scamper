import { projectUrl, type Backend } from '../../fs'
import { getAccount } from '../../fs/account'
import { NotSignedInError } from '../../fs/session'
import { fetchServer } from '../../fs/unreachable'
import { movedTo, type Closed, type Moved } from '../../live/messages'
import * as Connectivity from './connectivity'
import type { LiveDocument, LiveOptions, LiveSocket } from './live-document'

/** How long to wait for a file before showing it without a live connection. */
export const OPEN_WITHIN_MS = 5000

/** How often to ask for a file whose document is replaced each time. */
const MAX_TRIES = 3

/**
 * How often to look whether there is a connection, and how many times in a row there
 * may be none, while the server answers requests, before it counts as cut off.
 */
const LOOK_MS = 5000
const MAX_MISSES = 3

/** The code to edit files live is not there, as after a new release has replaced it. */
export class MissingCodeError extends Error {
  constructor() {
    super('A part of Scamper could not be loaded.')
    this.name = 'MissingCodeError'
  }
}

/** The files of a project on the server, edited live over one socket (#902). */
export class LiveFiles {
  private readonly serverUrl: string
  /** The id of the project that has the files. */
  private readonly project: string
  private readonly onSignedOut: () => void
  private readonly onCutOff: (isCutOff: boolean) => void
  private socket: LiveSocket | null = null
  private looking: ReturnType<typeof setInterval> | undefined
  private misses = 0
  /** A file that did not open in time, and goes on trying. The next `open` may take it. */
  private probe: LiveDocument | null = null
  /** Whether requests get through but sockets do not, as on some networks. */
  isCutOff = false

  /**
   * @param serverUrl the API's address, which may be only a path
   * @param backend has the project that they are in
   * @param onSignedOut called when the session has ended. Nothing is live after that.
   * @param onCutOff called when {@link isCutOff} has changed
   */
  constructor(
    serverUrl: string,
    { project }: Backend,
    onSignedOut: () => void = () => undefined,
    onCutOff: (isCutOff: boolean) => void = () => undefined,
  ) {
    this.serverUrl = serverUrl.replace(/\/+$/, '')
    if (project === undefined) throw new Error('Only the files of a project are edited live.')
    this.project = project.id
    this.onSignedOut = onSignedOut
    this.onCutOff = onCutOff
    // Not only for the first file: by then there can be a new release, without it.
    void import('./live-document').catch(() => undefined)
  }

  /**
   * Opens a file of text to edit it live.
   * @returns the file with its text, or why it can only be looked at: 'cut-off' while
   *          {@link isCutOff}, and 'not-a-document' if the server cannot edit it as text
   */
  async open(
    name: string,
    options: LiveOptions = {},
  ): Promise<LiveDocument | 'cut-off' | 'not-a-document'> {
    for (let tries = 0; tries < MAX_TRIES; tries++) {
      const answer = await documentOf(this.serverUrl, this.project, name)
      if (answer === undefined) throw new Error('There is no such file any more.')
      if (answer === 'not-a-document') return answer
      const { probe } = this
      this.probe = null
      // One that only takes long goes on where it was, or it would never be there.
      const isOnItsWay = probe?.docId === answer.docId && !probe.hasEnded
      if (!isOnItsWay) probe?.close()
      const file = isOnItsWay ? probe : await this.start(name, answer.docId, options)
      const how = await this.outcomeOf(file)
      if (how === 'ready') return file
      if (how === 'cut-off') {
        this.probe = file
        this.setCutOff(true)
        void file.ready.then(() => { if (this.probe === file) this.setCutOff(false) })
        return how
      }
      file.close()
    }
    throw new Error('The server keeps replacing it.')
  }

  /**
   * Opens the document `docId` again, which was that of the file `name`, and may have
   * another name now.
   * @returns the file with its text, or why not: 'cut-off' if it did not open in time,
   *          'replaced' if there is no such document any more, and otherwise which project
   *          it is in by now
   */
  async connect(
    name: string,
    docId: string,
  ): Promise<LiveDocument | 'cut-off' | 'replaced' | Moved> {
    const file = await this.start(name, docId, {})
    const how = await this.outcomeOf(file)
    if (how === 'ready') return file
    file.close()
    if (how === 'cut-off') return how
    return movedTo(how) === null ? 'replaced' : (how as Moved)
  }

  private async start(name: string, docId: string, options: LiveOptions): Promise<LiveDocument> {
    const client = await import('./live-document').catch(() => {
      throw new MissingCodeError()
    })
    if (this.socket === null) {
      const url = liveUrl(this.serverUrl, { project: this.project })
      this.socket = client.openSocket(url, this.onSignedOut)
      // Once the server says something. Some networks only seem to let a socket through.
      this.socket.on('connect', () => {
        this.misses = 0
        this.setCutOff(false)
      })
      this.looking = setInterval(() => void this.look(), LOOK_MS)
    }
    return new client.LiveDocument(name, docId, this.project, this.socket, options)
  }

  /**
   * @returns how it went with a file that was just started
   * @throws if the server cannot open it
   */
  private async outcomeOf(file: LiveDocument): Promise<Closed | 'ready' | 'cut-off'> {
    let how = await within(this.isCutOff ? 0 : OPEN_WITHIN_MS, file.ready)
    // Then it only takes long, as a large file does on a slow connection.
    while (how === undefined && this.isHeard) how = await within(OPEN_WITHIN_MS, file.ready)
    if (how !== 'unavailable') return how ?? 'cut-off'
    file.close()
    throw new Error('The server cannot open it at the moment.')
  }

  /** Whether the server has said something since the socket was opened. */
  private get isHeard(): boolean {
    const { status, lastMessageReceived = 0 } = this.socket ?? {}
    return (status as string) === 'connected' && lastMessageReceived > 0
  }

  /** Looks whether only sockets do not get through, rather than nothing at all. */
  private async look() {
    const { socket } = this
    const isAway = socket !== null &&
      // It does not try any more once the session has ended.
      socket.shouldConnect &&
      // Nor does the server say anything about no file.
      socket.configuration.providerMap.size > 0 &&
      !this.isHeard &&
      (await Connectivity.checkNow()) === 'online'
    this.misses = isAway ? this.misses + 1 : 0
    if (!isAway || this.misses < MAX_MISSES) return
    this.misses = 0
    this.setCutOff(true)
    // One that only seems open would stay so, also when others would get through again.
    if ((socket.status as string) === 'connected') socket.webSocket?.close()
  }

  private setCutOff(isCutOff: boolean) {
    if (this.isCutOff === isCutOff) return
    this.isCutOff = isCutOff
    this.onCutOff(isCutOff)
  }

  /** Connects again at once, for when the server is known to be back. */
  reconnect(): void {
    if (this.socket?.shouldConnect) void this.socket.connect()
  }

  /** Lets go of the connection. No file may be open any more. */
  close(): void {
    this.probe?.close()
    clearInterval(this.looking)
    this.socket?.destroy()
    this.socket = null
  }
}

/**
 * @param shows the id of the project that the page shows, or of the lab whose files it
 *        watches (#904)
 * @returns the address of the server's live channel for such a page
 */
export function liveUrl(
  serverUrl: string,
  shows: { project: string } | { lab: string },
): string {
  const url = new URL(`${serverUrl}/live`, window.location.href)
  url.protocol = url.protocol.replace('http', 'ws')
  // Where the server looks for it, since a WebSocket takes no headers.
  const account = getAccount()
  if (account !== null) url.searchParams.set('account', account)
  for (const [what, id] of Object.entries(shows)) url.searchParams.set(what, id)
  return url.href
}

/**
 * Asks for the id of a file's document, which is made if it has none yet.
 * @param project the id of the project that has the file
 * @returns it, or why there is none, or undefined if there is no such file
 */
export async function documentOf(
  serverUrl: string,
  project: string,
  name: string,
): Promise<{ docId: string } | 'not-a-document' | undefined> {
  const response = await fetchServer(`${projectUrl(serverUrl, { id: project })}/documents`, {
    method: 'POST',
    credentials: 'include',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ name }),
  })
  if (response.status === 401) throw new NotSignedInError()
  if (response.status === 404) return undefined
  if (response.status === 409) return 'not-a-document'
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
