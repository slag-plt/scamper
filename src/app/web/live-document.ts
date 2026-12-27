// This has Hocuspocus's client, so the IDE loads it only once there is a live file to open.

import { HocuspocusProvider, HocuspocusProviderWebsocket } from '@hocuspocus/provider'
import { Awareness } from 'y-protocols/awareness'
import * as Y from 'yjs'

import type { Backend } from '../../fs'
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
import * as Connectivity from './connectivity'
import type { Turns } from './turns'
import { WholeFileDocument, type SavingOptions } from './whole-file-document'

/** How long to wait for the server before taking it to be out of reach. */
const ANSWER_WITHIN_MS = 5000

/** How long until asking again for a file that the server cannot load. */
const RETRY_MS = 3000

/**
 * How often to look whether there is a connection, and how many times in a row there
 * may be none, while the server answers requests, before the file is saved as a whole.
 * Some networks let no socket through.
 */
const LOOK_MS = 5000
const MAX_MISSES = 3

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

export interface LiveOptions extends SavingOptions {
  /** Called when the name or the state may have changed. */
  onChange?: () => void
  /**
   * Called when `file` is deleted, or has another document, and its edits are saved, or
   * when it is in another project. Called again by its `refresh`. It can be opened again
   * if it has another document.
   */
  onEnded?: (file: LiveDocument) => void
  /** Called when the project may have other files now, or other people. */
  onProjectChanged?: () => void
}

/**
 * An open file that is edited live (#902): each edit goes to the server as it is
 * made, and those that others make come back. The server saves the file, and keeps
 * its history.
 *
 * Once the server has closed it, or cannot be reached this way, the file is saved as
 * a whole until it is opened again.
 */
export class LiveDocument implements OpenFile {
  readonly text: Y.Text
  readonly awareness: Awareness
  others: readonly Person[] = []
  private readonly docId: string
  private filename: string
  private readonly provider: HocuspocusProvider
  private readonly backend: Backend
  private readonly turns: Turns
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
  access: OpenFile['access'] = 'edit'
  /** What saves the file once it is not live any more. */
  private whole: WholeFileDocument | null = null
  /** Whether to open the file again to see what is in it, once its edits are saved. */
  private isOutdated = false
  /** Whether the file was deleted, and nothing was typed that would bring it back. */
  isDeleted = false
  /**
   * The project that has the file by now, if not this one. What is not stored goes there
   * once this is closed (see `UnsavedEdits.setAside`).
   */
  movedTo: string | null = null
  private phase: 'opening' | 'open' | 'closed' = 'opening'
  private readonly looking: ReturnType<typeof setInterval>
  private readonly sayingHere: ReturnType<typeof setInterval>
  private misses = 0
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
   * @param backend where to save the file if it is not live any more
   * @param turns shared with whatever deletes, renames or replaces files
   */
  constructor(
    name: string,
    docId: string,
    socket: LiveSocket,
    backend: Backend,
    turns: Turns,
    options: LiveOptions,
  ) {
    this.docId = docId
    this.filename = name
    this.backend = backend
    this.turns = turns
    this.options = options
    this.ready = new Promise((resolve) => { this.settleReady = resolve })

    const document = new Y.Doc()
    this.text = textIn(document)
    document.on('update', (update: Uint8Array, origin: unknown) => {
      this.noteText()
      if (origin !== this.provider) {
        this.unstored.push(update)
        this.isDeleted = false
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
      },
    })
    this.provider.attach()
    this.looking = setInterval(() => void this.look(socket), LOOK_MS)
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

  /** Looks whether only sockets do not get through, rather than nothing at all. */
  private async look(socket: LiveSocket) {
    const isCutOff =
      (socket.status as string) !== 'connected' &&
      (this.options.canSave?.() ?? true) &&
      (await Connectivity.checkNow()) === 'online'
    this.misses = isCutOff ? this.misses + 1 : 0
    if (this.misses === MAX_MISSES && this.phase === 'open' && this.whole === null) {
      this.goOnWhole()
    }
  }

  get name(): string {
    return this.whole?.name ?? this.filename
  }

  get state(): OpenFile['state'] {
    if (this.whole !== null) return this.whole.state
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
    if (this.phase !== 'open' || this.whole !== null) return
    const { filename, docId, provider, stored, prints, options, backend } = this
    const contents = this.text.toJSON()
    const print = fingerprint(contents)
    // Edits that were undone are nothing to keep, unless the database can have them.
    if (this.unstored.length > 0 && [...prints].some((each) => each !== print)) {
      // All that is not stored, whoever typed it, as `contents` has all of it too.
      const update = Y.encodeStateAsUpdate(
        provider.document, Y.encodeStateVector(stored.sv))
      options.unsavedEdits?.keep({
        project: this.movedTo ?? backend.project?.id,
        filename, contents, seen: [...prints], live: { docId, update },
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
    if (this.phase !== 'open' || this.whole !== null) return
    if (why === 'unavailable') {
      clearTimeout(this.retry)
      this.retry = setTimeout(() => void this.provider.authenticate(), RETRY_MS)
      return
    }
    this.movedTo = movedTo(why)
    if (this.movedTo !== null) {
      this.disconnected()
      this.release()
      this.tellMoved()
      return
    }
    this.isDeleted = why === 'gone' && this.unstored.length === 0
    this.isOutdated = true
    this.goOnWhole()
  }

  private tellMoved() {
    // So that it is known whether this browser has room for them.
    this.keepEdits()
    this.options.onEnded?.(this)
  }

  /** Saves the file as a whole from now on. */
  private goOnWhole() {
    const { filename, backend, turns, options, text, prints } = this
    const isSaved = this.unstored.length === 0
    let isSaid = false
    const onSaved = () => {
      options.onSaved?.()
      if (this.isOutdated && !isSaid) options.onEnded?.(this)
      isSaid = true
    }
    this.whole = new WholeFileDocument(
      filename, isSaved ? text.toJSON() : '', this.access, backend, turns,
      { ...options, onSaved }, text, isSaved ? undefined : prints)
    this.disconnected()
    this.release()
    if (isSaved) onSaved()
    else void this.whole.settled()
  }

  /** Lets go of the connection. */
  private release() {
    clearInterval(this.looking)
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
      const { whole } = this
      if (whole !== null) return version === 'forced' ? whole.pin() : whole.settled()
      const isStored = await this.ask(version)
      // Unless it is not live any more, and so not asked for its edits.
      if (this.whole === null && (!isStored || this.state === 'saved')) break
    }
    return this.state === 'saved'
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
  async refresh(): Promise<void> {
    if (this.movedTo !== null) this.tellMoved()
    else if (!this.isOutdated) await this.whole?.refresh()
    else if (this.whole?.state === 'saved') this.options.onEnded?.(this)
  }

  // Which the server also says, sooner or later than this.
  renamed(name: string): void {
    this.filename = name
    this.whole?.renamed(name)
  }

  close(): void {
    this.end()
    this.whole?.close()
  }

  discard(): void {
    if (this.movedTo === null) this.unstored = []
    this.end()
    this.whole?.discard()
  }

  private end() {
    if (this.phase === 'closed') return
    this.keepEdits()
    this.phase = 'closed'
    this.settleReady('unavailable')
    this.disconnected()
    if (this.movedTo !== null) this.options.unsavedEdits?.setAside()
    else if (this.whole === null) this.release()
  }
}
