// What goes over the live sockets (#902): the edits of open files, passed on between
// their pages by Hocuspocus and stored through `documents.ts`. The only file that
// knows of Hocuspocus.

import { Hocuspocus, type Connection, type Document } from '@hocuspocus/server'
import type { WebSocket } from 'ws'
import * as Y from 'yjs'

import type { Closed, PageMessage, ServerMessage } from '../../src/live/messages'
import { textIn, TEXT_NAME } from '../../src/live/text'
import {
  copyWith,
  DocumentEnded,
  MAX_LENGTH,
  type Documents,
  type Stored,
} from './documents'
import type { Shares } from './shares'

/** How long after an edit to store it, and the longest to put that off. */
const STORE_AFTER_MS = 500
const STORE_WITHIN_MS = 2000

/** How long after a failure to try to store again. */
const RETRY_MS = 5000

/** The most files a page may ask for in one go, as when watching a lab. */
const MAX_FILES_AT_ONCE = 1000

/** What Hocuspocus is told about a socket. */
interface Context {
  userId: string
}

export interface LiveDocuments {
  /** Takes what the page of `userId` says over `socket`. */
  connect: (socket: WebSocket, userId: string) => void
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
  documents: Documents,
  shares: Shares,
  retryMs = RETRY_MS,
): LiveDocuments {
  let isStopping = false
  /** Those that could not be stored. */
  const failing = new Set<Document>()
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
    async onAuthenticate({ documentName: id, context: { userId }, connectionConfig }) {
      if (!documents.isLive) throw new Refusal('off')
      const access = await shares.accessTo(userId, id).catch(unavailable)
      if (access === undefined) throw new Refusal('replaced')
      connectionConfig.readOnly = access === 'view'
    },

    async onLoadDocument({ documentName: id, document }) {
      // Yjs keeps an edit that builds on others which are not here, in case they
      // come, and however many. A page only sends such an edit before its first
      // sync, which then brings all that is missing.
      document.on('afterTransaction', () => {
        document.store.pendingStructs = null
        document.store.pendingDs = null
      })
      await documents
        .load(id, document, {
          onStored: (stored) => {
            tell(document, storedMessage(stored))
          },
          onRenamed: (name) => {
            tell(document, { is: 'renamed', name })
          },
          onAccessChanged: async () => {
            await Promise.all(document.getConnections().map(checkAccess))
          },
          onEnded: (reason) => {
            for (const connection of document.getConnections()) {
              connection.close({ code: 4404, reason })
            }
          },
        })
        .catch(unavailable)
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

    // Before anything is read to a page or taken from it, which `connected` is too late
    // for.
    async beforeHandleMessage({ connection }) {
      if (!(await mayStay(connection))) throw new Refusal('replaced')
    },

    beforeSync({ type, payload, document }) {
      const isUpdate = type !== 0
      return isUpdate && !isAllowed(document, payload)
        ? Promise.reject(new Refusal('refused'))
        : Promise.resolve()
    },

    async onStateless({ payload, document, connection }) {
      const asked = readMessage(payload)
      if (asked === undefined) return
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
      await keepTrying(document, documents.store(document.name))
    },

    // Once nobody has it open. What this throws keeps it here.
    async beforeUnloadDocument({ document }) {
      await keepTrying(document, documents.leave(document.name))
    },
  })

  /**
   * @returns whether a page may stay. It is checked once more after it has connected,
   *          since a document can take a while to load, and from then on whenever who may
   *          open the file changes.
   */
  function mayStay(connection: Connection): Promise<boolean> {
    return checks.get(connection) ?? checkAccess(connection)
  }

  function checkAccess(connection: Connection): Promise<boolean> {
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
    const { userId } = connection.context as Context
    let reason: Closed = 'replaced'
    try {
      const access = await shares.accessTo(userId, connection.document.name)
      if (access !== undefined && connection.readOnly === (access === 'view')) return true
    } catch (error) {
      console.error('Could not check who may open a document:', error)
      reason = 'unavailable'
    }
    connection.close({ code: 4404, reason })
    return false
  }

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
      keepTrying(document, documents.store(document.name))
        // Which it does not do while a page has it open.
        .then(() => hocuspocus.unloadDocument(document))
        .catch((error: unknown) => {
          console.error('Still could not store a document:', error)
        })
    }
  }, retryMs).unref()

  return {
    connect(socket, userId) {
      const client = hocuspocus.handleConnection(
        socket,
        new Request('http://localhost'),
        { userId },
      )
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

    async stop() {
      isStopping = true
      clearInterval(retry)
      const open = [...hocuspocus.documents.values()]
      const stores = await Promise.allSettled(open.map(({ name }) => documents.store(name)))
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

/** Says why a document does not open, given what went wrong. */
function unavailable(error: unknown): never {
  if (error instanceof DocumentEnded) throw new Refusal(error.why)
  console.error('Could not open a document:', error)
  throw new Refusal('unavailable')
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
