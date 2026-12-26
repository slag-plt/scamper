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

/**
 * The file server with files in memory: its own routes, answering `fetch`, and its own
 * live channel, on a real port. Everyone is signed in as {@link USER}.
 */
export class LiveServer {
  stores: ReturnType<typeof memoryStores>
  /** Whose session a page has, for those that connect and those that are here. */
  user: LiveUser = { id: USER }
  private port = 0
  private server: Server | null = null
  private live: LiveChannel | null = null

  private constructor(isLive: boolean) {
    this.stores = memoryStores(isLive)
  }

  /**
   * Starts a server for the tests of a page, which reach it by its address only.
   * @param isLive whether files are edited live there, or saved as wholes
   */
  static async start(isLive = true): Promise<LiveServer> {
    const server = new LiveServer(isLive)
    await server.start()
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
      answer(server.stores, input, init))
    vi.stubGlobal('WebSocket', webSocketOf({}))
    return server
  }

  get url(): string {
    return `http://127.0.0.1:${this.port}${API_ROOT}`
  }

  /** Starts it, at the same address as before if it was stopped. */
  async start(): Promise<void> {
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
    const { files, history, documentStore, documents } = this.stores
    vi.spyOn(console, 'error').mockReturnValue()
    vi.spyOn(documents, 'store').mockRejectedValue(new Error('killed'))
    await this.stop()
    this.stores.documents = new Documents({ files, history, documents: documentStore }, true)
  }

  /** Starts it again with live editing switched off, and the same files. */
  async switchOff(): Promise<void> {
    await this.stop()
    const { files } = this.stores
    const contents = await Promise.all((await files.list(SCRATCH)).map(async ({ name }) =>
      [name, await files.read(SCRATCH, name)] as const))
    this.stores = memoryStores(false)
    for (const [name, bytes] of contents) {
      if (bytes !== undefined) await this.stores.files.write(SCRATCH, name, bytes)
    }
    await this.start()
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
