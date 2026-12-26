import { HocuspocusProvider } from '@hocuspocus/provider'
import { expect, vi } from 'vitest'
import type { ClientOptions } from 'ws'
import * as Y from 'yjs'

import { LIVE_PATH } from '../../server/src/live'
import { fingerprint } from '../../src/fs/fs'
import type { PageMessage, ServerMessage } from '../../src/live/messages'
import { editTo, textIn } from '../../src/live/text'
import { webSocketOf } from '../stubs/live-server'

/** A page that has a file open live, with the client that the IDE will have. */
export interface LivePage {
  provider: HocuspocusProvider
  /** What the server has said, oldest first. */
  said: ServerMessage[]
  /** Why the server has closed the file, or did not open it. */
  closed: string[]
  text: () => string
  type: (contents: string) => void
  send: (message: PageMessage) => void
}

/**
 * Asks the server at `port` for a document, without waiting for it.
 * @param options what a browser sends along, the origin and cookies
 * @param query what the address ends in
 */
export function connectPage(
  id: string,
  port: number,
  options: ClientOptions,
  query = '',
): LivePage {
  const said: ServerMessage[] = []
  const closed: string[] = []
  const provider = new HocuspocusProvider({
    url: `ws://127.0.0.1:${port}${LIVE_PATH}${query}`,
    name: id,
    delay: 30,
    minDelay: 30,
    maxDelay: 30,
    WebSocketPolyfill: webSocketOf(options),
    onStateless: ({ payload }) => said.push(JSON.parse(payload) as ServerMessage),
    onAuthenticationFailed: ({ reason }) => closed.push(reason),
    // Also told when the connection breaks, by the browser and without a reason.
    onClose: ({ event }) => { if (event.reason !== '') closed.push(event.reason) },
  })
  const text = textIn(provider.document)
  return {
    provider,
    said,
    closed,
    text: () => text.toJSON(),
    type: (contents) => { editTo(text, contents) },
    send: (message) => { provider.sendStateless(JSON.stringify(message)) },
  }
}

/** Waits until `page` knows that all it holds is stored. */
export const toldStored = (page: LivePage) =>
  vi.waitFor(() => {
    const last = page.said.filter((message) => message.is === 'stored').at(-1)
    expect(last?.fingerprint).toBe(fingerprint(page.text()))
    const snapshot = Y.decodeSnapshot(Buffer.from(last?.snapshot ?? '', 'base64'))
    expect(Y.equalSnapshots(snapshot, Y.snapshot(page.provider.document))).toBe(true)
  }, { timeout: 5000 })
