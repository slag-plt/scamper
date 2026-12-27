import { HocuspocusProvider } from '@hocuspocus/provider'
import type { Awareness } from 'y-protocols/awareness'
import * as Y from 'yjs'
import { ref, shallowRef } from 'vue'

import type { Closed, ServerMessage } from '../../live/messages'
import type { Presence } from '../../live/person'
import { textIn } from '../../live/text'
import {
  awarenessOf,
  forgetOthers,
  SAY_HERE_MS,
  type LiveSocket,
} from '../web/live-document'

/**
 * A file that students edit, for a page that only watches it (#904). What they type arrives
 * as they do. The server tells nobody that this page is there, and takes nothing from it.
 */
export class WatchedFile {
  readonly docId: string
  readonly text: Y.Text
  readonly awareness: Awareness
  /** Its name, which can change. */
  readonly name = ref('')
  /** The ids of those who have it open to edit. */
  readonly here = shallowRef<ReadonlySet<string>>(new Set())
  /** Whether the server has closed it. What there is of the text is out of date by now. */
  readonly isOver = ref(false)
  /** Resolves once the text is there, or with why it cannot be. */
  readonly ready: Promise<Closed | 'ready'>
  private settleReady: (how: Closed | 'ready') => void = () => undefined
  private readonly provider: HocuspocusProvider
  private readonly sayingHere: ReturnType<typeof setInterval>

  /**
   * @param docId what the server calls the document of the file
   * @param socket a connection that says which lab it watches
   */
  constructor(docId: string, name: string, socket: LiveSocket) {
    this.docId = docId
    this.name.value = name
    this.ready = new Promise((resolve) => { this.settleReady = resolve })

    const document = new Y.Doc()
    this.text = textIn(document)
    this.awareness = awarenessOf(document)
    this.provider = new HocuspocusProvider({
      websocketProvider: socket,
      name: docId,
      document,
      awareness: this.awareness,
      // The page can have a file open twice.
      sessionAwareness: true,
      onSynced: () => { this.settleReady('ready') },
      onAwarenessChange: () => { this.noteWhoIsHere() },
      onStateless: ({ payload }) => {
        const message = JSON.parse(payload) as ServerMessage
        if (message.is === 'renamed') this.name.value = message.name
      },
      onAuthenticationFailed: ({ reason }) => { this.closedBy(reason as Closed) },
      onClose: ({ event }) => {
        forgetOthers(this.awareness)
        // Otherwise it is the connection that broke, and the file comes back with it.
        if (event.code === 1000 && event.reason !== '') this.closedBy(event.reason as Closed)
      },
    })
    this.provider.attach()
    // For an answer, without which the connection would be taken for dead while no student
    // does anything.
    this.sayingHere = setInterval(() => { this.awareness.setLocalState({}) }, SAY_HERE_MS)
  }

  private noteWhoIsHere() {
    const states = [...this.awareness.getStates().values()] as Presence[]
    this.here.value = new Set(states.flatMap(({ user }) => user?.id ?? []))
  }

  private closedBy(why: Closed) {
    this.isOver.value = true
    this.settleReady(why)
  }

  close(): void {
    this.closedBy('unavailable')
    clearInterval(this.sayingHere)
    this.provider.destroy()
  }
}

/**
 * @param place where in a file somebody edited it last, as `Group` has it
 * @returns how far into `text` that is now, or null if it is not in this text
 */
export function indexOf(place: string, text: Y.Text): number | null {
  if (text.doc === null) return null
  const position = Y.createRelativePositionFromJSON(JSON.parse(place))
  return Y.createAbsolutePositionFromRelativePosition(position, text.doc)?.index ?? null
}
