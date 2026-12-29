// @vitest-environment node

import type { IncomingHttpHeaders, IncomingMessage } from 'node:http'
import { Readable } from 'node:stream'
import { describe, expect, test, vi } from 'vitest'

import { readAll, readRequest } from '../../server/src/request-body'

const MB = 1024 * 1024
const FILE = '/api/v1/projects/p/fs/files/a.scm'
const VERSIONS = '/api/v1/projects/p/history/files/a.scm'
const PROJECTS = '/api/v1/projects'
const BYTES = { 'content-type': 'application/octet-stream' }

/** A request with `body`, which says how much of it was read. */
function requestWith(body: string | Buffer, headers: IncomingHttpHeaders = {}) {
  const bytes = Buffer.from(body)
  const chunks: Buffer[] = []
  for (let at = 0; at < bytes.length; at += 65536) chunks.push(bytes.subarray(at, at + 65536))
  const req = Readable.from(chunks, { objectMode: false }) as unknown as IncomingMessage
  const length = bytes.length === 0 ? {} : { 'content-length': bytes.length.toString() }
  return Object.assign(req, { headers: { ...length, ...headers } })
}

const ada = () => Promise.resolve('ada')
const nobody = () => Promise.resolve(null)

describe('a request of someone with a session', () => {
  test('has the bytes of a file, also of an empty one', async () => {
    expect(await readRequest(requestWith('(+ 1 2)', BYTES), FILE, ada))
      .toEqual({ userId: 'ada', body: new Uint8Array(Buffer.from('(+ 1 2)')) })
    expect(await readRequest(requestWith('', BYTES), FILE, ada))
      .toEqual({ userId: 'ada', body: new Uint8Array() })
  })

  test('has the JSON of anything else, if there is any', async () => {
    expect(await readRequest(requestWith('{"name":"Lab"}'), PROJECTS, ada))
      .toEqual({ userId: 'ada', body: { name: 'Lab' } })
    for (const body of ['', '{"name":']) {
      expect(await readRequest(requestWith(body), PROJECTS, ada))
        .toEqual({ userId: 'ada', body: undefined })
    }
  })

  test('can have 8 MB of what is in a file, and 1 MB of anything else', async () => {
    const isTaken = async (bytes: number, path: string, headers = {}) =>
      (await readRequest(requestWith(Buffer.alloc(bytes, ' '), headers), path, ada)) !== 'too large'
    expect(await isTaken(8 * MB, FILE, BYTES)).toBe(true)
    expect(await isTaken(8 * MB + 1, FILE, BYTES)).toBe(false)
    expect(await isTaken(8 * MB, VERSIONS)).toBe(true)
    expect(await isTaken(8 * MB + 1, VERSIONS)).toBe(false)
    expect(await isTaken(MB, PROJECTS)).toBe(true)
    expect(await isTaken(MB + 1, PROJECTS)).toBe(false)
  })

  // Or whoever was signed out could still save, or read, with a request that they had begun.
  test.each([
    ['', '(+ 1 2)', BYTES],
    [', also if it ends up empty', '', { ...BYTES, 'transfer-encoding': 'chunked' }],
  ])('is nobody\'s if the session ends while the body arrives%s', async (_, body, headers) => {
    const userOf = vi.fn(nobody).mockResolvedValueOnce('ada' as unknown as null)
    expect(await readRequest(requestWith(body, headers), FILE, userOf))
      .toMatchObject({ userId: null })
  })

  test('asks for the session only once if there is no body', async () => {
    const userOf = vi.fn(ada)
    await readRequest(requestWith(''), PROJECTS, userOf)
    expect(userOf).toHaveBeenCalledTimes(1)
  })
})

describe('a request of nobody (#977)', () => {
  test('has no body, however large it is, and is read to its end', async () => {
    const parse = vi.spyOn(JSON, 'parse')
    for (const body of ['{"name":"Lab"}', Buffer.alloc(9 * MB, ' ')]) {
      const req = requestWith(body)
      expect(await readRequest(req, PROJECTS, nobody)).toEqual({ userId: null, body: undefined })
      expect(req.readableEnded).toBe(true)
    }
    expect(parse).not.toHaveBeenCalled()
    parse.mockRestore()
  })
})

test('nothing is kept of a body that is too large', async () => {
  const held = () => process.memoryUsage().arrayBuffers
  const before = held()
  let most = 0

  async function* body() {
    for (let i = 0; i < 500; i++) {
      yield await Promise.resolve(Buffer.alloc(MB, 1))
      most = Math.max(most, held() - before)
    }
  }

  expect(await readAll(body(), MB)).toBeUndefined()
  // What is not kept is collected now and then.
  expect(most).toBeLessThan(250 * MB)
})

test('a request that breaks off does no harm', async () => {
  const req = Object.assign(new Readable({
    read() { this.destroy(new Error('aborted')) },
  }), { headers: BYTES }) as unknown as IncomingMessage
  expect(await readRequest(req, FILE, ada)).toBe('too large')
})
