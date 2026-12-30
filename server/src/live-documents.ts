// What goes over the live sockets (#902): the edits of open files, passed on between
// their pages by Hocuspocus and stored through `documents.ts`. The only file that
// knows of Hocuspocus.

import type { Duplex } from 'node:stream'
import { setImmediate as nextRound } from 'node:timers/promises'

import * as decoding from 'lib0/decoding'
import {
  Hocuspocus,
  isTransactionOrigin,
  type Connection,
  type Document,
} from '@hocuspocus/server'
import type { WebSocket } from 'ws'

import type { Closed, PageMessage, ServerMessage } from '../../src/live/messages'
import { applyInTime } from './apply-in-time'
import { DocumentEnded, MAX_TO_LOAD, partsOf, workOn, type Stored } from './documents'
import { FairShare } from './fair-share'
import { LiveTraffic } from './live-traffic'
import { isAllowed, isPlain } from './page-edits'
import { PageIds } from './page-ids'
import { presenceOf, type User } from './people'
import type { Stores } from './stores'

/** How long after an edit to store it, and the longest to put that off. */
const STORE_AFTER_MS = 500
const STORE_WITHIN_MS = 2000

/** How long after a failure to try to store again. */
const RETRY_MS = 5000

/** The most files a page may ask for in one go, as when watching a lab. */
const MAX_FILES_AT_ONCE = 1000

/** The most files that one person may have open on all of their pages, or watch in labs. */
export const MAX_OPEN = 100
const MAX_WATCHED = 2000

/** How often they may have the same one open. */
export const MAX_ALIKE = 20

/**
 * In how many parts all files may be together that one person has open. A million take 200 MB
 * of memory, and hundreds of hours to type. Only files with many are looked at.
 */
export const MAX_PARTS_OPEN = 1_000_000
const MANY_PARTS = MAX_PARTS_OPEN / MAX_OPEN

/** How much of what a page sends about files may wait that it has not asked to open. */
const MAX_UNASKED_BYTES = 1024 * 1024

/**
 * The longest name of a document in a message, which has the id of a session after it, and
 * the longest message that is no edit. Those take some hundred bytes.
 */
const MAX_NAME_BYTES = 200
const MAX_OTHER_BYTES = 10 * 1024

/** The kinds of messages that can have an edit, as Hocuspocus numbers them. */
const WITH_EDITS = [0, 4]

/** Of how many documents to remember whose page each id is. */
const MAX_REMEMBERED = 10_000

/** About how long the server works to see whether a page may open a file. */
const ASK_MS = 0.5

/**
 * What else is noted for that until the file has loaded, as if it took the longest. Or
 * someone could ask for any number of files before it is known what the first one took.
 */
const DEPOSIT_MS = MAX_TO_LOAD

/** And to pass one message on to one page. */
const PASS_ON_MS = 0.01

/** What Hocuspocus is told about a socket: whose page it is, and what that shows. */
interface Context {
  user: User
  /** The id of the project that the page shows. It is let in to no file if it does not say. */
  projectId: string | undefined
  /**
   * The id of a lab (#904), if the page watches the files of its projects instead. Nobody
   * else is told of it: it only reads, says nothing of itself, and changes no history.
   */
  labId: string | undefined
}

const isWatching = ({ context }: Pick<Connection, 'context'>) =>
  (context as Context).labId !== undefined

export interface LiveDocuments {
  /**
   * Takes what a page says over `socket`, which `stream` brings.
   * @returns what ends that at once, also for what was sent already
   */
  connect: (socket: WebSocket, stream: Duplex, page: Context) => () => void
  /**
   * Closes each file for the pages that may not have it open any more. Something other than
   * this server can have changed that, as when an administrator deletes an account.
   */
  checkAccess: () => Promise<void>
  /** @returns how many people have a file open, other than to watch a lab */
  peopleHere: () => number
  /** Takes no more edits, and stores those that it has taken. */
  stop: () => Promise<void>
}

/** Closes one file for a page. Without a message, or Hocuspocus logs it. */
class Refusal extends Error {
  constructor(readonly reason: Closed) {
    super()
  }
}

/** @param retryMs overrides {@link RETRY_MS}, for the tests */
export function createLiveDocuments(
  { projects, labs, documents }: Pick<Stores, 'projects' | 'labs' | 'documents'>,
  retryMs = RETRY_MS,
): LiveDocuments {
  let isStopping = false
  /** Those that could not be stored, or not in full, which is tried again. */
  const failing = new Set<Document>()
  /** Those that nobody has open to edit any more, and that have no version of that yet. */
  const unfinished = new WeakSet<Document>()
  /** Whether each page may stay in the file that it has open, by the last check. */
  const checks = new WeakMap<Connection, Promise<boolean>>()
  /** The sockets from which nothing more is taken. */
  const over = new WeakSet<object>()
  const share = new FairShare()
  const traffic = new LiveTraffic(share)
  /** When the server began to handle a message of each page. */
  const began = new WeakMap<Connection, number>()
  /**
   * Whose page each id is, by the document. Kept also when nobody has it open, since someone
   * can still be typing without a connection.
   */
  const pageIds = new Map<string, PageIds<Connection>>()

  const hocuspocus = new Hocuspocus<Context>({
    quiet: true,
    debounce: STORE_AFTER_MS,
    maxDebounce: STORE_WITHIN_MS,
    maxPendingDocuments: MAX_FILES_AT_ONCE,
    // A page may hold a socket without any file open.
    authenticationTimeout: Infinity,
    maxUnauthenticatedQueueSize: MAX_UNASKED_BYTES,

    // Each time that a page opens a file, or comes back to it.
    async onAuthenticate({ documentName: id, context, connectionConfig }) {
      const { user } = context
      const deposit = isWatching({ context }) ? 0 : DEPOSIT_MS
      await share.take(user.id, ASK_MS + deposit)
      try {
        connectionConfig.readOnly = await isReadOnly(id, context)
        // Whoever watches a lab opens hundreds of files, so nothing stays noted for that.
        if (isWatching({ context })) share.spend(user.id, -ASK_MS)
      } catch (error) {
        throw new Refusal(reasonFor(error))
      } finally {
        // Also if the page has gone away by then, or the file does not open.
        void loadingEnds(id).then(() => { share.spend(user.id, -deposit) })
      }
    },

    async onLoadDocument({ documentName: id, document, context }) {
      // Yjs keeps an edit that builds on others which are not here, in case they
      // come, and however many. A page only sends such an edit before its first
      // sync, which then brings all that is missing.
      document.on('afterTransaction', () => {
        document.store.pendingStructs = null
        document.store.pendingDs = null
      })
      // Yjs takes someone out who has said nothing for half a minute, and a browser lets a
      // page that is hidden do so only once a minute. They leave with their connection.
      clearInterval(document.awareness._checkInterval as NodeJS.Timeout)
      await documents
        .load(id, document, {
          onStored: (stored) => {
            tell(document, storedMessage(stored))
          },
          onRenamed: (name) => {
            tell(document, { is: 'renamed', name })
          },
          onFilesChanged: () => {
            tell(document, { is: 'project-changed' })
          },
          onAccessChanged: async (userId) => {
            const affected = document.getConnections().filter(({ context }) =>
              userId === undefined || (context as Context).user.id === userId)
            await checkAgain(affected)
            tell(document, { is: 'project-changed' })
          },
          onEnded: (reason) => {
            // It can be loaded again without its last edits, which any page may bring back.
            if (reason === 'replaced') pageIds.get(id)?.forgetSynced()
            for (const connection of document.getConnections()) {
              connection.close({ code: 4404, reason })
            }
          },
        }, authorOf)
        .catch((error: unknown) => { throw new Refusal(reasonFor(error)) })
      if (!isWatching({ context })) share.spend(context.user.id, workOn(document).toLoad)
      rememberIds(id)
    },

    // What the page may have missed: a new name, and that its edits were stored just
    // as its connection broke. The name goes first, since it is ready after the other.
    async connected({ documentName: id, connection }) {
      if (hasTooMany(connection)) {
        connection.close({ code: 4404, reason: 'unavailable' })
        return
      }
      if (!(await mayStay(connection))) return
      const status = documents.statusOf(id)
      if (status === undefined) {
        // It can have ended while the page was on its way in.
        connection.close({ code: 4404, reason: 'replaced' })
      } else {
        const { name, stored } = status
        const renamed: ServerMessage = { is: 'renamed', name }
        connection.sendStateless(JSON.stringify(renamed))
        connection.sendStateless(JSON.stringify(storedMessage(stored)))
      }
    },

    // Before a page is answered, or anything taken from it, which `connected` is too late
    // for. What others type can still reach a page while it is checked.
    async beforeHandleMessage({ connection }) {
      if (!(await mayStay(connection)) || over.has(connection.webSocket)) {
        throw new Refusal('replaced')
      }
      began.set(connection, performance.now())
    },

    // Nothing in between waits for anything else, so this is how long it has worked, but for
    // passing it on to everyone, which comes later.
    afterHandleMessage({ document, connection, context }) {
      if (isWatching({ context })) return Promise.resolve()
      const now = performance.now()
      const passingOn = document.getConnectionsCount() * PASS_ON_MS
      share.spend(context.user.id, now - (began.get(connection) ?? now) + passingOn)
      return Promise.resolve()
    },

    beforeSync({ type, payload, document, connection }) {
      // The page only asks for what it lacks.
      if (type === 0) return Promise.resolve()
      if (connection.readOnly) {
        // Nothing is taken, but Hocuspocus reads the first of it, to say so.
        return type === 2 || isPlain(payload)
          ? Promise.resolve()
          : Promise.reject(new Refusal('refused'))
      }
      const { name } = document
      const { user } = connection.context
      const ids = pageIds.get(name)
      if (
        !documents.hasRoomFor(name, payload.length) ||
        !isAllowed(document, payload, (id) => ids?.mayTypeAs(user.id, id) ?? true)
      ) {
        return Promise.reject(new Refusal('refused'))
      }
      const wasStored = documents.isStored(name)
      try {
        // And not by Hocuspocus, which would only log that it failed, and go on with a
        // document that is of no use any more.
        applyInTime(document, payload, { source: 'connection', connection })
        // It does so after this, for as long again. So that finds an update without parts.
        payload.fill(0, 0, 2)
        // Whoever makes the first edit after a store pays for the next.
        if (wasStored && !documents.isStored(name)) share.spend(user.id, workOn(document).toStore)
        // The first that a page sends is all that it has, whoever typed it.
        if (type === 1) ids?.synced(connection)
      } catch (error) {
        console.error(`Could not apply an edit to document ${name}:`, error)
        // First, or this page would send it once more, as the others do with theirs.
        connection.close({ code: 4404, reason: 'refused' })
        documents.letGo(name)
        return Promise.reject(new Refusal('refused'))
      }
      // It is stored then, and closed until something else is.
      return partsOf(document) > MANY_PARTS && hasTooMany(connection)
        ? Promise.reject(new Refusal('unavailable'))
        : Promise.resolve()
    },

    // A page says where its own cursor is. Whose that is, the server says, or anyone
    // could pass for somebody else, or for a thousand people.
    beforeHandleAwareness({ states, removedClients, document, connection }) {
      if (connection === undefined) return Promise.resolve()
      if (isWatching(connection)) {
        states.clear()
        removedClients.clear()
        const message: ServerMessage = { is: 'watching' }
        connection.sendStateless(JSON.stringify(message))
        return Promise.resolve()
      }
      const { user } = connection.context
      const ids = pageIds.get(document.name)
      for (const [client, state] of states) {
        if (ids?.claim(connection, user.id, client)) states.set(client, presenceOf(user, state))
        else states.delete(client)
      }
      for (const client of removedClients) {
        if (!ids?.isOwn(connection, client)) removedClients.delete(client)
      }
      return Promise.resolve()
    },

    async onStateless({ payload, document, connection }) {
      const asked = readMessage(payload)
      if (asked === undefined || isWatching(connection)) return
      const { n } = asked
      // Versions are for those who edit. The database is not asked for one that is there.
      const mayKeep = !connection.readOnly && !documents.isKept(document.name)
      const version = mayKeep ? asked.version : 'due'
      const answer = (isStored: boolean) => {
        const message: ServerMessage = { is: 'answer', n, isStored }
        connection.sendStateless(JSON.stringify(message))
      }
      try {
        await keepTrying(document, documents.store(document.name, version))
        answer(true)
      } catch (error) {
        console.error('Could not store a document:', error)
        answer(false)
      }
    },

    async onStoreDocument({ document }) {
      await keepTrying(document, storeAgain(document))
    },

    // The history gets a version as the last one leaves who may have edited it, and not
    // only once nobody watches it any more.
    async onDisconnect({ document, context }) {
      if (!isWatching({ context }) && isLeft(document)) {
        await keepTrying(document, finish(document))
      }
    },

    // Once nobody has it open. What this throws keeps it here.
    async beforeUnloadDocument({ document }) {
      await keepTrying(document, storeLast(document))
    },
  })

  /** Waits for a document to load that a page was just let into, if it does. */
  async function loadingEnds(id: string): Promise<void> {
    // Hocuspocus begins with that at once.
    await nextRound()
    await hocuspocus.loadingDocuments.get(id)?.catch(() => undefined)
  }

  /** Goes on to remember whose page each id is in a document, and forgets the oldest others. */
  function rememberIds(id: string): void {
    const ids = pageIds.get(id) ?? new PageIds()
    pageIds.delete(id)
    pageIds.set(id, ids)
    for (const other of pageIds.keys()) {
      if (pageIds.size <= MAX_REMEMBERED) return
      if (!hocuspocus.documents.has(other)) pageIds.delete(other)
    }
  }

  /** @returns whether the person at `connection` has more files open than they may, or larger */
  function hasTooMany(connection: Connection): boolean {
    const isWatched = isWatching(connection)
    const idOf = ({ context }: Connection) => (context as Context).user.id
    const alikeIn = (document: Document) => document.getConnections()
      .filter((each) => idOf(each) === idOf(connection) && isWatching(each) === isWatched)
      .length
    const open = [...hocuspocus.documents.values()].filter((document) => alikeIn(document) > 0)
    const sumOf = (each: (document: Document) => number) =>
      open.reduce((sum, document) => sum + each(document), 0)
    return alikeIn(connection.document) > MAX_ALIKE ||
      sumOf(alikeIn) > (isWatched ? MAX_WATCHED : MAX_OPEN) ||
      (!isWatched && sumOf(partsOf) > MAX_PARTS_OPEN)
  }

  /** @returns whether nobody has a document open, except to watch it */
  const isLeft = (document: Document) => document.getConnections().every(isWatching)

  /** Stores a document as the last one leaves who may have edited it, with a version. */
  async function finish(document: Document) {
    // Noted first: if the database hangs, others can want to store it before this fails.
    unfinished.add(document)
    await documents.leave(document.name)
    unfinished.delete(document)
  }

  /** Stores a document for the last time, with the version that is still missing, if any. */
  const storeLast = (document: Document) =>
    isLeft(document) && !unfinished.has(document)
      ? documents.store(document.name, 'none')
      : finish(document)

  /**
   * @returns whether a page may only read a document
   * @throws a {@link DocumentEnded} if not even that, or if it is not in the project shown
   */
  async function isReadOnly(id: string, { user, projectId, labId }: Context): Promise<boolean> {
    const isIn = await documents.projectOf(id)
    if (isIn === undefined) throw new DocumentEnded('replaced')
    if (labId !== undefined) {
      if (await labs.mayWatch(user.id, labId, isIn)) return true
      throw new DocumentEnded('replaced')
    }
    const role = await projects.roleOf(user.id, isIn)
    if (role === undefined) throw new DocumentEnded('replaced')
    // Or this page would go on with a file that is not in its project any more.
    if (isIn !== projectId) throw new DocumentEnded(`moved:${isIn}`)
    return role === 'view' || documents.isFull(isIn)
  }

  /**
   * @returns whether a page may stay. It is checked once more after it has connected,
   *          since a document can take a while to load, and from then on whenever who has
   *          the project changes.
   */
  async function mayStay(connection: Connection): Promise<boolean> {
    if (!checks.has(connection)) void checkAgain([connection])
    return (await checks.get(connection)) ?? false
  }

  /** Checks whether each of those pages may stay, which none is taken to until it is done. */
  async function checkAgain(connections: Connection[]): Promise<void> {
    const reasonToClose = askingOnce()
    const all = connections.map((connection) => {
      const check = closeIf(connection, reasonToClose(connection).catch(reasonFor))
      checks.set(connection, check)
      return check
    })
    await Promise.all(all)
  }

  /**
   * Closes a file for a page if there is a reason to. The page then asks for the file
   * again, and learns what it may do now.
   * @returns whether the file stays open
   */
  async function closeIf(connection: Connection, asked: Promise<Closed | undefined>) {
    const reason = await asked
    if (reason !== undefined) connection.close({ code: 4404, reason })
    return reason === undefined
  }

  /**
   * @returns a function that tells why a page may not go on with its file as it does, if so,
   *          and fails if that cannot be told. It asks once for all pages of one person that
   *          show the same, and one thing after the other: all at once, they would hold up
   *          everything else.
   */
  function askingOnce() {
    const answers = new Map<string, Promise<boolean>>()
    let last: Promise<unknown> = Promise.resolve()

    return async ({ document, context, readOnly }: Connection) => {
      const { user, projectId, labId } = context as Context
      const key = JSON.stringify([document.name, user.id, projectId, labId])
      let answer = answers.get(key)
      if (answer === undefined) {
        answer = last.then(() => isReadOnly(document.name, context as Context))
        answers.set(key, answer)
        last = answer.catch(() => undefined)
      }
      try {
        return readOnly === (await answer) ? undefined : 'replaced'
      } catch (error) {
        if (error instanceof DocumentEnded) return error.why
        throw error
      }
    }
  }

  /** Stores a document that may be edited further, unless it is only watched. */
  const storeAgain = (document: Document) =>
    isLeft(document) ? storeLast(document) : documents.store(document.name)

  /** Waits for `storing`. If that fails, the document is stored again later. */
  async function keepTrying(document: Document, storing: Promise<void>) {
    try {
      await storing
      failing.delete(document)
    } catch (error) {
      failing.add(document)
      // Not if all that is missing is a version of it in the history.
      if (!documents.isStored(document.name)) tell(document, { is: 'unstored' })
      throw error
    }
  }

  const retry = setInterval(() => {
    for (const document of failing) {
      keepTrying(document, storeAgain(document))
        // Which it does not do while a page has it open.
        .then(() => hocuspocus.unloadDocument(document))
        .catch((error: unknown) => {
          console.error('Still could not store a document:', error)
        })
    }
  }, retryMs).unref()

  return {
    connect(socket, stream, page) {
      // Open for as long as anything is left that it sent: once Hocuspocus cannot answer
      // one message, it drops all that follow. But closed after that, by which it knows of a
      // page that went away while a file was loaded for it.
      const answers = {
        readyState: socket.OPEN as number,
        send: (message: Uint8Array) => { messages.send(message) },
        close: (code?: number, reason?: string) => { socket.close(code, reason) },
      }
      const client = hocuspocus.handleConnection(answers, new Request('http://localhost'), page)
      const messages = traffic.open(socket, stream, page.user.id, (message) => {
        if (isStopping || over.has(answers)) return
        if (isInShape(message)) client.handleMessage(message)
        else socket.terminate()
      }, page.labId === undefined)
      const close = (event?: { code: number; reason: string }) => {
        answers.readyState = socket.CLOSED
        client.handleClose(event)
      }
      // It closes sockets that it does not hear from, and a hidden page is silent.
      socket.on('pong', () => {
        client.touch()
      })
      socket.on('close', (code, reason) => {
        // Not before the last that the page has typed is there.
        void messages.finish().then(() => { close({ code, reason: reason.toString() }) })
      })
      return () => {
        over.add(answers)
        messages.clear()
        close()
      }
    },

    async checkAccess() {
      const reasonToClose = askingOnce()
      for (const document of hocuspocus.documents.values()) {
        for (const connection of document.getConnections()) {
          try {
            const reason = await reasonToClose(connection)
            if (reason !== undefined) connection.close({ code: 4404, reason })
          } catch (error) {
            // While the database does not answer, whoever is here may stay.
            console.error('Could not check who has a document open:', error)
          }
        }
      }
    },

    peopleHere() {
      const connections = [...hocuspocus.documents.values()]
        .flatMap((document) => document.getConnections())
        .filter((connection) => !isWatching(connection))
      return new Set(connections.map(({ context }) => (context as Context).user.id)).size
    },

    async stop() {
      isStopping = true
      clearInterval(retry)
      const open = [...hocuspocus.documents.values()]
      // With a version, or who edited each since the last would be forgotten.
      const stores = await Promise.allSettled(open.map(storeLast))
      for (const store of stores) {
        if (store.status === 'rejected') {
          console.error('Stopped without storing a document:', store.reason)
        }
      }
    },
  }
}

/**
 * @returns whether nothing in a message is too long that Hocuspocus keeps for as long as a
 *          document is open, such as its name, with which each message starts
 */
function isInShape(message: Uint8Array): boolean {
  try {
    const decoder = decoding.createDecoder(message)
    if (decoding.readVarUint8Array(decoder).length > MAX_NAME_BYTES) return false
    return message.length <= MAX_OTHER_BYTES || WITH_EDITS.includes(decoding.readVarUint(decoder))
  } catch {
    return false
  }
}

/** @returns what a page asks for, or undefined if this server does not know that */
function readMessage(payload: string): PageMessage | undefined {
  try {
    const { is, n, version } = JSON.parse(payload) as Partial<PageMessage>
    if (is !== 'store' || typeof n !== 'number') return undefined
    return { is, n, version: version === 'forced' ? version : 'due' }
  } catch {
    return undefined
  }
}

/** @returns why a document does not open, given what went wrong */
function reasonFor(error: unknown): Closed {
  if (error instanceof DocumentEnded) return error.why
  console.error('Could not open a document:', error)
  return 'unavailable'
}

/** @returns the id of whose page an edit came from, if it came from one */
function authorOf(origin: unknown): string | undefined {
  return isTransactionOrigin(origin) && origin.source === 'connection'
    ? (origin.connection.context as Context).user.id
    : undefined
}

/** Tells every page that has `document` open. */
function tell(document: Document, message: ServerMessage): void {
  document.broadcastStateless(JSON.stringify(message))
}

function storedMessage({ snapshot, fingerprint }: Stored): ServerMessage {
  return {
    is: 'stored',
    snapshot: Buffer.from(snapshot).toString('base64'),
    fingerprint,
  }
}
