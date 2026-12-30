// @vitest-environment node

import type { IncomingHttpHeaders, IncomingMessage } from 'node:http'
import { Readable } from 'node:stream'
import { afterEach, describe, expect, test, vi } from 'vitest'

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

afterEach(() => { vi.restoreAllMocks() })

const ada = () => Promise.resolve('ada')
const nobody = () => Promise.resolve(null)
const always = () => Promise.resolve(true)

describe('a request of someone with a session', () => {
  test('has the bytes of a file, also of an empty one', async () => {
    expect(await readRequest(requestWith('(+ 1 2)', BYTES), FILE, ada, always))
      .toEqual({ userId: 'ada', body: new Uint8Array(Buffer.from('(+ 1 2)')) })
    expect(await readRequest(requestWith('', BYTES), FILE, ada, always))
      .toEqual({ userId: 'ada', body: new Uint8Array() })
  })

  test('has the JSON of anything else, if there is any', async () => {
    expect(await readRequest(requestWith('{"name":"Lab"}'), PROJECTS, ada, always))
      .toEqual({ userId: 'ada', body: { name: 'Lab' } })
    for (const body of ['', '{"name":']) {
      expect(await readRequest(requestWith(body), PROJECTS, ada, always))
        .toEqual({ userId: 'ada', body: undefined })
    }
  })

  test('can have 8 MB of what is in a file, and 1 MB of anything else', async () => {
    const isTaken = async (bytes: number, path: string, headers = {}) =>
      (await readRequest(requestWith(Buffer.alloc(bytes, ' '), headers), path, ada, always)) !== 'too large'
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
    expect(await readRequest(requestWith(body, headers), FILE, userOf, always))
      .toMatchObject({ userId: null })
  })

  test('asks for the session only once if there is no body', async () => {
    const userOf = vi.fn(ada)
    await readRequest(requestWith(''), PROJECTS, userOf, always)
    expect(userOf).toHaveBeenCalledTimes(1)
  })
})

describe('a request with very many values', () => {
  const isTaken = async (body: string, headers = {}) =>
    (await readRequest(requestWith(body, headers), VERSIONS, ada, always)) !== 'too large'
  const list = (length: number, value: string) => `[${Array(length).fill(value).join(',')}]`

  test('is too large, since they take far more memory than the body', async () => {
    const parse = vi.spyOn(JSON, 'parse')
    for (const value of ['{}', '[]', '1', '""', '{"a":1}', '"\\\\"', '"\\""']) {
      expect(await isTaken(list(20_000, value))).toBe(false)
    }
    // Also if it is in another.
    expect(await isTaken(`${'['.repeat(20_000)}${']'.repeat(20_000)}`)).toBe(false)
    expect(await isTaken(`{"contents":"x","more":{"a":${list(20_000, '1')}}}`)).toBe(false)
    expect(parse).not.toHaveBeenCalled()
  })

  test('is not if they are all in a text, or are the names of many files', async () => {
    for (const contents of ['[{,'.repeat(100_000), '"[{,'.repeat(100_000), '\\",['.repeat(100_000)]) {
      const read = await readRequest(
        requestWith(JSON.stringify({ contents })), VERSIONS, ada, always)
      expect(read).toEqual({ userId: 'ada', body: { contents } })
    }
    expect(await isTaken(list(19_000, '"labs/lists.scm"'))).toBe(true)
    // Nor in what is no JSON.
    expect(await isTaken(list(30_000, '1'), BYTES)).toBe(true)
  })
})

describe('a request of someone with very many', () => {
  test('is not read before its turn', async () => {
    const req = requestWith('(+ 1 2)', BYTES)
    let begin = (_: boolean) => { /* not yet */ }
    const read = readRequest(req, FILE, ada, (userId) => {
      expect(userId).toBe('ada')
      return new Promise((resolve) => { begin = resolve })
    })
    await new Promise((resolve) => setTimeout(resolve, 20))
    expect(req.readableDidRead).toBe(false)
    begin(true)
    expect(await read).toMatchObject({ userId: 'ada', body: expect.any(Uint8Array) as unknown })
  })

  test('is read to its end if it gets none, and not kept', async () => {
    const req = requestWith(Buffer.alloc(9 * MB, ' '), BYTES)
    expect(await readRequest(req, FILE, ada, () => Promise.resolve(false))).toBe('too many')
    expect(req.readableEnded).toBe(true)
  })
})

describe('a request of nobody (#977)', () => {
  test('has no body, however large it is, and is read to its end', async () => {
    const parse = vi.spyOn(JSON, 'parse')
    for (const body of ['{"name":"Lab"}', Buffer.alloc(9 * MB, ' ')]) {
      const req = requestWith(body)
      expect(await readRequest(req, PROJECTS, nobody, always)).toEqual({ userId: null, body: undefined })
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

test('what arrives in parts is copied into one, since each takes memory of its own', async () => {
  async function* body(sizes: number[]) {
    // One that is used again and again, so that it can tell whether they are kept.
    const part = Buffer.alloc(MB)
    let next = 0
    for (const size of sizes) {
      for (let i = 0; i < size; i++) part[i] = next++ % 251
      yield await Promise.resolve(part.subarray(0, size))
    }
  }

  const count = (length: number) => Buffer.from(Array.from({ length }, (_, i) => i % 251))

  expect(await readAll(body(Array<number>(5000).fill(1)), MB)).toEqual(count(5000))
  expect(await readAll(body([3, 0, 70_000, 1, 200_000]), MB)).toEqual(count(270_004))
  // Up to the last byte that there may be.
  expect(await readAll(body([600, 399, 1]), 1000)).toEqual(count(1000))
  expect(await readAll(body([600, 399, 2]), 1000)).toBeUndefined()
  expect(await readAll(body([1001, 1]), 1000)).toBeUndefined()
  expect(await readAll(body([]), 0)).toEqual(count(0))
})

test('a request that breaks off does no harm', async () => {
  const req = Object.assign(new Readable({
    read() { this.destroy(new Error('aborted')) },
  }), { headers: BYTES }) as unknown as IncomingMessage
  expect(await readRequest(req, FILE, ada, always)).toBe('too large')
})
