// What goes over the live sockets (#902): the edits of open files, passed on between
// their pages by Hocuspocus and stored through `documents.ts`. The only file that
// knows of Hocuspocus.

import {
  Hocuspocus,
  isTransactionOrigin,
  type Connection,
  type Document,
} from '@hocuspocus/server'
import type { WebSocket } from 'ws'
import * as Y from 'yjs'

import type { Closed, PageMessage, ServerMessage } from '../../src/live/messages'
import type { Presence } from '../../src/live/person'
import { textIn, TEXT_NAME } from '../../src/live/text'
import {
  copyWith,
  DocumentEnded,
  MAX_LENGTH,
  type Stored,
} from './documents'
import { presenceOf, type User } from './people'
import type { Stores } from './stores'

/** How long after an edit to store it, and the longest to put that off. */
const STORE_AFTER_MS = 500
const STORE_WITHIN_MS = 2000

/** How long after a failure to try to store again. */
const RETRY_MS = 5000

/** The most files a page may ask for in one go, as when watching a lab. */
const MAX_FILES_AT_ONCE = 1000

/** What Hocuspocus is told about a socket: whose page it is, and what that shows. */
interface Context {
  user: User
  /** The id of a project, or undefined for the Scratch project of `user`. */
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
  /** Takes what a page says over `socket`. */
  connect: (socket: WebSocket, page: Context) => void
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

  const hocuspocus = new Hocuspocus<Context>({
    quiet: true,
    debounce: STORE_AFTER_MS,
    maxDebounce: STORE_WITHIN_MS,
    maxPendingDocuments: MAX_FILES_AT_ONCE,
    // A page may hold a socket without any file open.
    authenticationTimeout: Infinity,

    // Each time that a page opens a file, or comes back to it.
    async onAuthenticate({ documentName: id, context, connectionConfig }) {
      connectionConfig.readOnly = await isReadOnly(id, context).catch(refuse)
    },

    async onLoadDocument({ documentName: id, document }) {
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
            await Promise.all(affected.map(checkAgain))
            tell(document, { is: 'project-changed' })
          },
          onEnded: (reason) => {
            for (const connection of document.getConnections()) {
              connection.close({ code: 4404, reason })
            }
          },
        }, authorOf)
        .catch(refuse)
    },

    // What the page may have missed: a new name, and that its edits were stored just
    // as its connection broke. The name goes first, since it is ready after the other.
    async connected({ documentName: id, connection }) {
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
      if (!(await mayStay(connection))) throw new Refusal('replaced')
    },

    beforeSync({ type, payload, document }) {
      const isUpdate = type !== 0
      return isUpdate && !isAllowed(document, payload)
        ? Promise.reject(new Refusal('refused'))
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
      const here = document.awareness.getStates() as ReadonlyMap<number, Presence>
      let own = ([...document.getClients(connection)] as number[]).at(0)
      const isOwn = (client: number) => {
        // One that is here already is of this page too, if it comes back before its last
        // connection is seen to be gone.
        if ((here.get(client)?.user?.id ?? user.id) === user.id) own ??= client
        return client === own
      }
      for (const [client, state] of states) {
        if (isOwn(client)) states.set(client, presenceOf(user, state))
        else states.delete(client)
      }
      for (const client of removedClients) {
        if (!isOwn(client)) removedClients.delete(client)
      }
      return Promise.resolve()
    },

    async onStateless({ payload, document, connection }) {
      const asked = readMessage(payload)
      if (asked === undefined || isWatching(connection)) return
      const { n } = asked
      // Versions are for those who edit.
      const version = connection.readOnly ? 'due' : asked.version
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
    const shown = projectId ?? (await projects.scratchOf(user.id))
    if (isIn !== shown) throw new DocumentEnded(`moved:${isIn}`)
    return role === 'view'
  }

  /**
   * @returns whether a page may stay. It is checked once more after it has connected,
   *          since a document can take a while to load, and from then on whenever who has
   *          the project changes.
   */
  function mayStay(connection: Connection): Promise<boolean> {
    return checks.get(connection) ?? checkAgain(connection)
  }

  function checkAgain(connection: Connection): Promise<boolean> {
    const check = closeUnlessAllowed(connection)
    checks.set(connection, check)
    return check
  }

  /**
   * Closes a file for a page that may not do the same with it any more. The page then
   * asks for the file again, and learns what it may do now.
   * @returns whether the file stays open
   */
  async function closeUnlessAllowed(connection: Connection): Promise<boolean> {
    const reason = await reasonToClose(connection).catch(reasonFor)
    if (reason !== undefined) connection.close({ code: 4404, reason })
    return reason === undefined
  }

  /**
   * @returns why a page may not go on with its file as it does, if so
   * @throws if it cannot be told
   */
  async function reasonToClose({ document, context, readOnly }: Connection) {
    try {
      const isSame = readOnly === (await isReadOnly(document.name, context as Context))
      return isSame ? undefined : 'replaced'
    } catch (error) {
      if (error instanceof DocumentEnded) return error.why
      throw error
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
    connect(socket, page) {
      const client = hocuspocus.handleConnection(socket, new Request('http://localhost'), page)
      socket.on('message', (data: Buffer) => {
        if (!isStopping) client.handleMessage(new Uint8Array(data))
      })
      // It closes sockets that it does not hear from, and a hidden page is silent.
      socket.on('pong', () => {
        client.touch()
      })
      socket.on('close', (code, reason) => {
        client.handleClose({ code, reason: reason.toString() })
      })
    },

    // One after the other: all at once, they would hold up everything else while the
    // database hangs.
    async checkAccess() {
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

function refuse(error: unknown): never {
  throw new Refusal(reasonFor(error))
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

/**
 * @returns whether `document` may take `update`: it holds nothing but text as an
 *          editor has it, and not too much. Anything else would stay in the document
 *          for good, and stop the editor of everyone who opens it.
 */
function isAllowed(document: Y.Doc, update: Uint8Array): boolean {
  let added = 0
  for (const struct of Y.decodeUpdate(update).structs) {
    if (!(struct instanceof Y.Item)) continue
    const { content, parent, parentSub } = struct
    // Null for what goes beside something else, which this then also is in.
    const isInText = parent === null || (parent as unknown) === TEXT_NAME
    if (!isInText || parentSub !== null) return false
    if (content instanceof Y.ContentString && !content.str.includes('\r')) {
      added += content.str.length
    } else if (!(content instanceof Y.ContentDeleted)) {
      return false
    }
  }
  // Counted in full only if it may matter, since the update can delete as well.
  return (
    textIn(document).length + added <= MAX_LENGTH ||
    textIn(copyWith(document, update)).length <= MAX_LENGTH
  )
}
