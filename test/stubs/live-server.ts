import { once } from 'node:events'
import { createServer, type Server } from 'node:http'
import type { AddressInfo } from 'node:net'
import { vi } from 'vitest'
import { WebSocket, type ClientOptions } from 'ws'

import { API_ROOT } from '../../server/src/api'
import { Documents } from '../../server/src/documents'
import {
  createLiveChannel,
  LIVE_SERVER_OPTIONS,
  type LiveChannel,
  type LiveUser,
} from '../../server/src/live'
import { createLiveDocuments } from '../../server/src/live-documents'
import { memoryStores } from '../../server/src/store'
import type { LiveFiles } from '../../src/app/web/live-files'
import { answer, SCRATCH, USER } from './file-server'

/** How long the server waits to store again what it could not. */
export const RETRY_MS = 50

/** The browser's own, except that it sends along what a page of the site would. */
export const webSocketOf = (options: ClientOptions) =>
  class extends WebSocket {
    constructor(url: string) {
      super(url, options)
      // Nor does the browser's throw what nobody listens for, such as when a page is
      // closed while it is still connecting.
      this.on('error', () => undefined)
    }
  }

/** What the network does to sockets that are opened from now on. */
let network: {
  isBlocked?: boolean
  /** After how many ms a socket's first message arrives, its second, and so on. */
  delayOf?: (count: number) => number
} = {}

/** The browser's own on that network, also for pages that are open already. */
class PageSocket extends webSocketOf({}) {
  private readonly delayOf = network.delayOf
  private count = 0

  constructor(url: string) {
    super(network.isBlocked ? 'ws://127.0.0.1:1' : url)
  }

  override emit(event: string, ...args: unknown[]): boolean {
    const delay = event === 'message' ? (this.delayOf?.(++this.count) ?? 0) : 0
    if (delay === 0) return super.emit(event, ...args)
    if (delay < Infinity) setTimeout(() => super.emit(event, ...args), delay)
    return true
  }
}

/**
 * Lets no socket through from now on, although the server answers requests, as on some
 * networks. Those that are open stay so.
 * @returns what lets them through again
 */
export function blockSockets(): () => void {
  network = { isBlocked: true }
  return () => { network = {} }
}

/**
 * Has sockets get what the server says only later, or never if that is Infinity.
 * @param delayOf as in {@link network}
 * @returns what ends that, for those that are opened then
 */
export function delaySockets(delayOf: (count: number) => number): () => void {
  network = { delayOf }
  return () => { network = {} }
}

/** Has `live` know of that at once, rather than after trying for a while. */
export function noteCutOff(live: LiveFiles): void {
  const setCutOff = Reflect.get(live, 'setCutOff') as (isCutOff: boolean) => void
  setCutOff.call(live, true)
}

/**
 * The file server with files in memory: its own routes, answering `fetch`, and its own
 * live channel, on a real port. Everyone is signed in as {@link USER}.
 */
export class LiveServer {
  stores = memoryStores()
  /** Whose session a page has, for those that connect and those that are here. */
  user: LiveUser = { id: USER, name: USER }
  private port = 0
  private server: Server | null = null
  private live: LiveChannel | null = null

  /** Starts a server for the tests of a page, which reach it by its address only. */
  static async start(): Promise<LiveServer> {
    const server = new LiveServer()
    await server.start()
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
      answer(server.stores, input, init))
    network = {}
    vi.stubGlobal('WebSocket', PageSocket)
    return server
  }

  get url(): string {
    return `http://127.0.0.1:${this.port}${API_ROOT}`
  }

  /** Starts it, at the same address as before if it was stopped. */
  async start(): Promise<void> {
    await this.stores.projects.scratchOf(USER)
    this.server = createServer(LIVE_SERVER_OPTIONS).listen(this.port, '127.0.0.1')
    this.live = createLiveChannel(this.server, {
      isTrusted: () => Promise.resolve(true),
      userOf: () => Promise.resolve(this.user),
      documents: createLiveDocuments(this.stores, RETRY_MS),
      beatMs: 200,
    })
    await once(this.server, 'listening')
    this.port = (this.server.address() as AddressInfo).port
  }

  /** Stops it as a signal does. */
  async stop(): Promise<void> {
    if (this.server === null) return
    const stopped = once(this.server, 'close')
    this.server.close()
    await this.live?.close()
    await stopped
    this.server = null
  }

  /** Stops it at once, so that what it has not stored is gone. */
  async kill(): Promise<void> {
    const { projects, files, history, labStore, documentStore, documents } = this.stores
    vi.spyOn(console, 'error').mockReturnValue()
    vi.spyOn(documents, 'store').mockRejectedValue(new Error('killed'))
    await this.stop()
    this.stores.documents = new Documents(
      { projects, files, history, labs: labStore, documents: documentStore })
  }

  /**
   * Has nothing get through to it any more, as on a computer without a network.
   * @returns what ends that
   */
  async unplug(): Promise<() => Promise<void>> {
    const real = globalThis.fetch
    vi.stubGlobal('fetch', vi.fn(() => Promise.reject(new TypeError('Failed to fetch'))))
    await this.stop()
    return async () => {
      vi.stubGlobal('fetch', real)
      await this.start()
    }
  }

  /** Saves a file as something that saves whole ones does. */
  async put(name: string, contents: string | Uint8Array): Promise<void> {
    const bytes = typeof contents === 'string' ? new TextEncoder().encode(contents) : contents
    await this.stores.documents.write({ projectId: SCRATCH, name }, bytes)
  }

  /** @returns what is stored, by name, whatever is open */
  async files(): Promise<Record<string, string>> {
    const { files } = this.stores
    const entries = (await files.list(SCRATCH)).map(async ({ name }) =>
      [name, new TextDecoder().decode(await files.read(SCRATCH, name))] as const)
    return Object.fromEntries(await Promise.all(entries))
  }
}
