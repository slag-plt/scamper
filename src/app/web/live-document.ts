// This has Hocuspocus's client, so the IDE loads it only once there is a live file to open.

import { HocuspocusProvider, HocuspocusProviderWebsocket } from '@hocuspocus/provider'
import { Awareness } from 'y-protocols/awareness'
import * as Y from 'yjs'

import { getAccount } from '../../fs/account'
import { fingerprint } from '../../fs/fs'
import {
  movedTo,
  type Closed,
  type PageMessage,
  type ServerMessage,
} from '../../live/messages'
import type { OpenFile } from '../../live/open-file'
import type { Person, Presence } from '../../live/person'
import { textIn } from '../../live/text'
import type { UnsavedEdits } from './unsaved-edits'

/** How long to wait for the server before taking it to be out of reach. */
const ANSWER_WITHIN_MS = 5000

/** How long until asking again for a file that the server cannot load. */
const RETRY_MS = 3000

/**
 * How often to say that this page is here. Everyone is told, this page too, and that is
 * how it knows that its connection works. After {@link SILENCE_MS} without a word it makes
 * another, which is more than the minute that a browser lets a hidden page sleep.
 */
export const SAY_HERE_MS = 15_000
const SILENCE_MS = 90_000

/** How long after an edit to keep it in the browser, if it is not stored by then. */
const KEEP_AFTER_MS = 1000

/** How often to store again what changes while it is being stored. */
const MAX_ROUNDS = 5

/** The code that the server closes a socket with once there is no session. */
const SIGNED_OUT = 4401

/** The same for a page that has sent too much at once, which is WebSocket's own. */
const TOO_BIG = 1009

/** The connection to the server, which all open files share. */
export type LiveSocket = HocuspocusProviderWebsocket

/**
 * Connects to the server, again and again if need be, except once the session has
 * ended.
 */
export function openSocket(url: string, onSignedOut: () => void): LiveSocket {
  const socket = new HocuspocusProviderWebsocket({
    url,
    maxDelay: 5000,
    messageReconnectTimeout: SILENCE_MS,
    onClose: ({ event }) => {
      if (event.code !== SIGNED_OUT) return
      socket.disconnect()
      onSignedOut()
    },
  })
  return socket
}

/** @returns who has the file of `document` open, by what the server says */
export function awarenessOf(document: Y.Doc): Awareness {
  const awareness = new Awareness(document)
  // It takes out whoever is silent for half a minute, which a hidden page is. The server
  // says when someone leaves.
  clearInterval(awareness._checkInterval as ReturnType<typeof setInterval>)
  return awareness
}

/**
 * To call once the connection is lost, or Yjs would drop what is said of the others when
 * there is one again.
 */
export function forgetOthers({ meta, clientID }: Awareness): void {
  for (const client of meta.keys()) if (client !== clientID) meta.delete(client)
}

/** @returns everyone who has the file open, each once, by name */
export function peopleIn(awareness: Awareness): Person[] {
  const people = new Map<string, Person>()
  for (const { user } of awareness.getStates().values() as Iterable<Presence>) {
    if (user !== undefined) people.set(user.id, user)
  }
  return [...people.values()].sort((a, b) => a.name.localeCompare(b.name))
}

/** @returns whether those are the same people */
export const areSame = (some: readonly Person[], others: readonly Person[]) =>
  some.map(({ id }) => id).join() === others.map(({ id }) => id).join()

export interface LiveOptions {
  /** Where edits are kept until they are stored. */
  unsavedEdits?: UnsavedEdits | null
  /** Called when everything is stored. */
  onSaved?: () => void
  /** Called when the server cannot store the edits. It goes on trying. */
  onSaveError?: (error: Error) => void
  /** Called when anything but the text may have changed, such as the name or the state. */
  onChange?: () => void
  /**
   * Called when the server has closed `file` for good, see {@link LiveDocument.hasEnded},
   * and again by its `refresh`.
   */
  onEnded?: (file: LiveDocument) => void
  /** Called when the project may have other files now, or other people. */
  onProjectChanged?: () => void
}

/**
 * An open file that is edited live (#902): each edit goes to the server as it is
 * made, and those that others make come back. The server saves the file, and keeps
 * its history. While there is no connection, one can go on typing.
 */
export class LiveDocument implements OpenFile {
  readonly text: Y.Text
  readonly awareness: Awareness
  others: readonly Person[] = []
  readonly docId: string
  private filename: string
  /** The id of the project that has the file. Without one it is the account's Scratch. */
  private readonly project: string | undefined
  private readonly provider: HocuspocusProvider
  private readonly options: LiveOptions
  /** The edits made here that are not in the database yet, as far as is known. */
  private unstored: Uint8Array[] = []
  /** What was in the database when the server last said so. */
  private stored = Y.emptySnapshot
  /**
   * Fingerprints of the texts that the database can have: the one it is known to, and
   * each that came after it.
   */
  private readonly prints = new Set<string>()
  /** Whether each edit reaches the server as it is made. */
  private isConnected = false
  /** What the server let this page do as it opened the file. */
  access: 'edit' | 'view' = 'edit'
  /** The project that has the file by now, if not this one. */
  movedTo: string | null = null
  /** Whether the server does not take the edits, as when the text gets too long. */
  private isRefused = false
  private phase: 'opening' | 'open' | 'ended' | 'closed' = 'opening'
  private readonly sayingHere: ReturnType<typeof setInterval>
  private retry: ReturnType<typeof setTimeout> | undefined
  /** Runs while there are edits to keep in the browser. */
  private keeping: ReturnType<typeof setTimeout> | undefined
  private hasKept = false
  /** What is asked of the server, by its number, to be told whether it was done. */
  private readonly asked = new Map<number, (isStored: boolean) => void>()
  private lastAsked = 0

  /** Resolves once the text is there, or with why it cannot be. */
  readonly ready: Promise<Closed | 'ready'>
  private settleReady: (how: Closed | 'ready') => void = () => undefined

  /**
   * @param docId what the server calls the document of the file
   * @param project the id of the project that `socket` is for, if not of Scratch
   */
  constructor(
    name: string,
    docId: string,
    project: string | undefined,
    socket: LiveSocket,
    options: LiveOptions,
  ) {
    this.docId = docId
    this.filename = name
    this.project = project
    this.options = options
    this.ready = new Promise((resolve) => { this.settleReady = resolve })

    const document = new Y.Doc()
    this.text = textIn(document)
    document.on('update', (update: Uint8Array, origin: unknown) => {
      this.noteText()
      if (origin !== this.provider) {
        this.unstored.push(update)
        this.changed()
      }
      // Also after what others typed, which is part of what is kept.
      if (this.unstored.length > 0) {
        this.keeping ??= setTimeout(() => { this.keepEdits() }, KEEP_AFTER_MS)
      }
    })

    const awareness = this.awareness = awarenessOf(document)
    this.provider = new HocuspocusProvider({
      websocketProvider: socket,
      name: docId,
      document,
      awareness,
      // Or the file could not be opened again before the server has let go of it.
      sessionAwareness: true,
      onSynced: () => {
        const access = this.provider.authorizedScope === 'readonly' ? 'view' : 'edit'
        if (this.phase === 'opening') this.access = access
        // That has changed while there was no connection.
        if (this.access !== access) {
          this.closedBy('replaced')
          return
        }
        this.isConnected = true
        this.noteText()
        if (this.phase === 'opening') this.phase = 'open'
        // Which nobody could tell this page while it was not connected.
        else this.options.onProjectChanged?.()
        this.sayHere()
        this.settleReady('ready')
        this.changed()
      },
      onAwarenessChange: () => { this.noteOthers() },
      onStateless: ({ payload }) => { this.receive(JSON.parse(payload) as ServerMessage) },
      onAuthenticationFailed: ({ reason }) => { this.closedBy(reason as Closed) },
      onClose: ({ event }) => {
        this.disconnected()
        // This one was closed, and not the connection.
        if (event.code === 1000 && event.reason !== '') this.closedBy(event.reason as Closed)
        // Or it would send that again as soon as it is back.
        if (event.code === TOO_BIG && this.unstored.length > 0) this.closedBy('refused')
      },
    })
    this.provider.attach()
    this.sayingHere = setInterval(() => { if (this.isConnected) this.sayHere() }, SAY_HERE_MS)
  }

  /**
   * Says that this page is here, and what it said last. Yjs drops what is no newer than
   * the last it was told, as after the connection broke. It has nothing to say any more if
   * the browser kept the page while its user was on another one.
   */
  private sayHere() {
    this.awareness.setLocalState(this.awareness.getLocalState() ?? {})
  }

  /** Notes who has the file open, which is not to say where they are in it. */
  private noteOthers() {
    const others = peopleIn(this.awareness).filter(({ id }) => id !== getAccount())
    if (areSame(others, this.others)) return
    this.others = others
    this.changed()
  }

  /** Notes that the server has the text as it is now, and may store it. */
  private noteText() {
    if (this.isConnected) this.prints.add(fingerprint(this.text.toJSON()))
  }

  get name(): string {
    return this.filename
  }

  /**
   * Whether the server has closed the file for good: it was deleted, has another document
   * or is in another project, or this page may do more or less with it than before. It
   * can only be looked at then, and edits that were not stored are for `bringBack`.
   */
  get hasEnded(): boolean {
    return this.phase === 'ended'
  }

  get state(): OpenFile['state'] {
    if (this.unstored.length === 0) return 'saved'
    return this.isConnected ? 'saving' : 'kept'
  }

  private changed() {
    this.options.onChange?.()
  }

  /** Keeps the edits in the browser, for as long as they are not stored. */
  private keepEdits() {
    clearTimeout(this.keeping)
    this.keeping = undefined
    if (this.phase !== 'open' && !this.hasEnded) return
    const { filename, docId, provider, stored, prints, options } = this
    const contents = this.text.toJSON()
    const print = fingerprint(contents)
    // Edits that were undone are nothing to keep, unless the database can have them.
    if (this.unstored.length > 0 && [...prints].some((each) => each !== print)) {
      // All that is not stored, whoever typed it, as `contents` has all of it too.
      const update = Y.encodeStateAsUpdate(
        provider.document, Y.encodeStateVector(stored.sv))
      options.unsavedEdits?.keep({
        project: this.movedTo ?? this.project,
        filename, contents, seen: [...prints],
        // Or they would be refused once more.
        live: this.isRefused ? undefined : { docId, update },
      })
      this.hasKept = true
    } else if (this.hasKept) {
      options.unsavedEdits?.drop()
      this.hasKept = false
    }
  }

  // ---------- what the server says ----------

  private receive(message: ServerMessage) {
    switch (message.is) {
      case 'stored': {
        const bytes = Uint8Array.from(atob(message.snapshot), (c) => c.charCodeAt(0))
        const snapshot = Y.decodeSnapshot(bytes)
        this.unstored = this.unstored.filter(
          (update) => !Y.snapshotContainsUpdate(snapshot, update))
        this.stored = snapshot
        if (this.unstored.length === 0) this.prints.clear()
        this.prints.add(message.fingerprint)
        if (this.state === 'saved') {
          this.keepEdits()
          this.options.onSaved?.()
        }
        break
      }
      case 'unstored':
        // Or it is about what others typed.
        if (this.unstored.length > 0) {
          this.options.onSaveError?.(new Error('The server cannot store it at the moment.'))
        }
        break
      case 'renamed':
        this.filename = message.name
        break
      case 'project-changed':
        this.options.onProjectChanged?.()
        return
      case 'answer':
        this.asked.get(message.n)?.(message.isStored)
        break
    }
    this.changed()
  }

  private disconnected() {
    this.isConnected = false
    forgetOthers(this.awareness)
    for (const answer of this.asked.values()) answer(false)
    this.changed()
  }

  private closedBy(why: Closed) {
    this.settleReady(why)
    if (this.phase !== 'open') return
    if (why === 'unavailable') {
      clearTimeout(this.retry)
      this.retry = setTimeout(() => void this.provider.authenticate(), RETRY_MS)
      return
    }
    this.movedTo = movedTo(why)
    this.isRefused = why === 'refused'
    this.keepEdits()
    this.phase = 'ended'
    // What is typed from here on would not be in what is kept.
    this.access = 'view'
    this.disconnected()
    this.release()
    this.options.onEnded?.(this)
  }

  /** Lets go of the connection. */
  private release() {
    clearInterval(this.sayingHere)
    clearTimeout(this.retry)
    this.provider.destroy()
  }

  // ---------- storing ----------

  settled(): Promise<boolean> {
    return this.store('due')
  }

  pin(): Promise<boolean> {
    return this.store('forced')
  }

  private async store(version: PageMessage['version']): Promise<boolean> {
    if (version === 'due' && this.state === 'saved') return true
    // The page may be about to close.
    this.keepEdits()
    // Again if more was typed meanwhile, but not on and on, as a program can change
    // the file for as long as it runs.
    for (let round = 0; round < MAX_ROUNDS; round++) {
      if (!(await this.ask(version)) || this.state === 'saved') break
    }
    return this.hasEnded ? this.leaveEdits() : this.state === 'saved'
  }

  /**
   * Leaves what is not stored to `bringBack`, for a file that the server does not take
   * edits of any more.
   * @returns whether the browser has it, or there is nothing
   */
  private leaveEdits(): boolean {
    this.keepEdits()
    if (this.hasKept && !(this.options.unsavedEdits?.setAside() ?? false)) return false
    this.hasKept = false
    this.unstored = []
    return true
  }

  /** @returns whether the server says that it is done, before long */
  private async ask(version: PageMessage['version']): Promise<boolean> {
    if (!this.isConnected) return false
    const n = ++this.lastAsked
    const message: PageMessage = { is: 'store', n, version }
    let timeout: ReturnType<typeof setTimeout> | undefined
    const answer = new Promise<boolean>((resolve) => {
      this.asked.set(n, resolve)
      timeout = setTimeout(() => { resolve(false) }, ANSWER_WITHIN_MS)
    })
    this.provider.sendStateless(JSON.stringify(message))
    try {
      return await answer
    } finally {
      clearTimeout(timeout)
      this.asked.delete(n)
    }
  }

  /**
   * Adds the edits of an earlier visit, unless somebody has changed the file since:
   * then the text would not be `contents`, as it was there.
   * @param update everything that was not stored then
   * @returns 'there' if the file has them already. They may not be stored yet.
   */
  addEarlier(update: Uint8Array, contents: string): 'added' | 'there' | 'changed' {
    const { document } = this.provider
    if (Y.snapshotContainsUpdate(Y.snapshot(document), update)) {
      if (!Y.snapshotContainsUpdate(this.stored, update)) this.unstored.push(update)
      return 'there'
    }
    const copy = new Y.Doc()
    Y.applyUpdate(copy, Y.encodeStateAsUpdate(document))
    Y.applyUpdate(copy, update)
    if (textIn(copy).toJSON() !== contents) return 'changed'
    Y.applyUpdate(document, update)
    return 'added'
  }

  // ---------- the rest ----------

  // The server sends what others change as they do.
  refresh(): Promise<void> {
    if (this.hasEnded) this.options.onEnded?.(this)
    return Promise.resolve()
  }

  // Which the server also says, sooner or later than this.
  renamed(name: string): void {
    this.filename = name
  }

  close(): void {
    if (this.phase === 'closed') return
    this.keepEdits()
    this.phase = 'closed'
    this.settleReady('unavailable')
    this.disconnected()
    this.release()
  }

  discard(): void {
    this.unstored = []
    this.close()
  }
}
