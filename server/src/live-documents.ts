// What goes over the live sockets (#902): the edits of open files, passed on between
// their pages by Hocuspocus and stored through `documents.ts`. The only file that
// knows of Hocuspocus.

import { Hocuspocus, type Document } from '@hocuspocus/server'
import type { WebSocket } from 'ws'
import * as Y from 'yjs'

import type { Closed, PageMessage, ServerMessage } from '../../src/live/messages'
import { textIn, TEXT_NAME } from '../../src/live/text'
import {
  copyWith,
  DocumentEnded,
  MAX_LENGTH,
  type Stored,
} from './documents'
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
  userId: string
  /** The id of a project, or undefined for the Scratch project of `userId`. */
  projectId: string | undefined
}

export interface LiveDocuments {
  /** Takes what a page says over `socket`. */
  connect: (socket: WebSocket, page: Context) => void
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
  { projects, documents }: Pick<Stores, 'projects' | 'documents'>,
  retryMs = RETRY_MS,
): LiveDocuments {
  let isStopping = false
  /** Those that could not be stored. */
  const failing = new Set<Document>()

  const hocuspocus = new Hocuspocus<Context>({
    quiet: true,
    debounce: STORE_AFTER_MS,
    maxDebounce: STORE_WITHIN_MS,
    maxPendingDocuments: MAX_FILES_AT_ONCE,
    // A page may hold a socket without any file open.
    authenticationTimeout: Infinity,

    // Each time that a page opens a file, or comes back to it.
    async onAuthenticate({ documentName: id, context }) {
      if (!documents.isLive) throw new Refusal('off')
      await checkProject(id, context).catch(refuse)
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
          onFilesChanged: () => {
            tell(document, { is: 'files-changed' })
          },
          onEnded: (reason) => {
            for (const connection of document.getConnections()) {
              connection.close({ code: 4404, reason })
            }
          },
        })
        .catch(refuse)
    },

    // What the page may have missed: a new name, and that its edits were stored just
    // as its connection broke. The name goes first, since it is ready after the other.
    async connected({ documentName: id, connection, context }) {
      // It can have ended or moved while the page was on its way in.
      const why = await checkProject(id, context).then(() => undefined, reasonFor)
      const status = documents.statusOf(id)
      if (why !== undefined || status === undefined) {
        connection.close({ code: 4404, reason: why ?? 'replaced' })
      } else {
        const { name, stored } = status
        const renamed: ServerMessage = { is: 'renamed', name }
        connection.sendStateless(JSON.stringify(renamed))
        connection.sendStateless(JSON.stringify(storedMessage(stored)))
      }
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
      const { n, version } = asked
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

  /** @throws a {@link DocumentEnded} if the page may not have the document `id` open */
  async function checkProject(id: string, { userId, projectId }: Context): Promise<void> {
    const isIn = await documents.projectOf(id)
    const role = isIn && (await projects.roleOf(userId, isIn))
    if (role === undefined) throw new DocumentEnded('replaced')
    // Or this page would go on with a file that is not in its project any more.
    const shown = projectId ?? (await projects.scratchOf(userId))
    if (isIn !== shown) throw new DocumentEnded(`moved:${isIn}`)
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

/** @returns why a document does not open, given what went wrong */
function reasonFor(error: unknown): Closed {
  if (error instanceof DocumentEnded) return error.why
  console.error('Could not open a document:', error)
  return 'unavailable'
}

function refuse(error: unknown): never {
  throw new Refusal(reasonFor(error))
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
