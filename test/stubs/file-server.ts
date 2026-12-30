import { Blob as NodeBlob } from 'node:buffer'
import { buffer } from 'node:stream/consumers'

import { route, type Stores } from '../../server/src/api'
import { memoryStores } from '../../server/src/store'
import { projectUrl } from '../../src/fs'
import type { OpenProject } from '../../src/fs/backend'

/** The API root the client under test is created with. */
export const BASE_URL = 'https://files.example/api/v1'

/** The signed-in user that every request is from. */
export const USER = 'user-1'

/** Their project, which has the files that they see. */
export const SCRATCH = await memoryStores().projects.scratchOf(USER)

/** What a page knows of it. */
export const SCRATCH_PROJECT: OpenProject = {
  id: SCRATCH, name: 'Scratch', owner: USER, role: 'owner', others: [], isScratch: true,
}

/** Where its files are, for a client that is created without a backend. */
export const SCRATCH_URL = projectUrl(BASE_URL, SCRATCH_PROJECT)

/**
 * Answers one `fetch` with the server's own routes, so that a test of the client
 * covers the actual contract (paths, encodings, status codes) and not a mock
 * that could drift from server/src/api.ts.
 */
export async function answer(
  stores: Stores,
  input: string | URL,
  init: RequestInit = {},
  now = new Date(),
): Promise<Response> {
  // Contents travel as bytes and everything else as JSON (#385).
  const body =
    typeof init.body === 'string'
      ? (JSON.parse(init.body) as unknown)
      : ArrayBuffer.isView(init.body)
        ? init.body
        : undefined
  const headers = new Headers(init.headers)
  // A page lists the projects first, which makes this one.
  await stores.projects.scratchOf(USER)
  const reply = await route(
    {
      method: init.method ?? 'GET',
      path: new URL(input.toString()).pathname,
      query: new URL(input.toString()).searchParams,
      body,
      ifMatch: headers.get('If-Match') ?? undefined,
      // Which a browser says by itself.
      isFromSite: true,
      now,
      userId: USER,
    },
    stores,
  )
  const { gzip } = reply
  if (gzip !== undefined) {
    // One of Node's, since those of jsdom cannot be streamed.
    const blob = async () => new NodeBlob([await buffer(gzip)])
    return { ok: true, status: reply.status, blob } as unknown as Response
  }
  return {
    ok: reply.status >= 200 && reply.status < 300,
    status: reply.status,
    statusText: '',
    json: () => Promise.resolve(reply.body),
    arrayBuffer: () =>
      Promise.resolve((reply.bytes ?? new Uint8Array()).slice().buffer),
  } as Response
}
