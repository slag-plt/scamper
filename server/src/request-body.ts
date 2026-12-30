// What arrives with a request, and how much of it is kept.
//
// Its own module since importing `index.ts` starts a server, as `session-user.ts` says.

import type { IncomingMessage } from 'node:http'

import type { TakeTurn } from './at-once'

/** The largest contents of a file that are taken. An edit may have as much. */
const MAX_CONTENTS_BYTES = 8 * 1024 * 1024

/** The largest body of anything else, such as the names of files to copy. */
const MAX_FIELDS_BYTES = 1024 * 1024

/**
 * How many values such a body may have. Each takes far more memory than the few bytes that it
 * can be, and 8 MB of them took 170 MB. The most that a page sends are the names of the 1,000
 * files that one can copy at once.
 */
const MAX_VALUES = 20_000

/** The content type a file's contents travel under, in both directions. */
export const OCTET_STREAM = 'application/octet-stream'

// No byte of another character has any of these values in UTF-8.
const [QUOTE, BACKSLASH, COMMA, OPEN_LIST, OPEN_OBJECT] = Buffer.from('"\\,[{')

/**
 * Reads a body to its end.
 *
 * One that is too large is read to its end all the same, without keeping it. The
 * proxy answers 502 if the server hangs up on it, which the IDE takes for a lost
 * connection (#889).
 *
 * @param body null if there is none
 * @returns it, or undefined if it is larger than `maxBytes` or breaks off
 */
export async function readAll(
  body: AsyncIterable<Uint8Array> | null,
  maxBytes: number,
): Promise<Buffer<ArrayBuffer> | undefined> {
  // Not a list of what arrives: each part of one takes about 200 bytes more than it has, and
  // someone can send a single byte at a time.
  let kept = Buffer.alloc(0)
  let size = 0
  try {
    for await (const chunk of body ?? []) {
      const start = size
      size += chunk.length
      if (size > maxBytes) {
        kept = Buffer.alloc(0)
        continue
      }
      if (size > kept.length) {
        const larger = Buffer.alloc(Math.min(Math.max(size, 2 * kept.length), maxBytes))
        larger.set(kept)
        kept = larger
      }
      kept.set(chunk, start)
    }
  } catch {
    return undefined
  }
  return size <= maxBytes ? kept.subarray(0, size) : undefined
}

/**
 * Finds out whose request `req` is, and reads its body if it is anyone's. Nothing of it is
 * kept otherwise, or anybody could fill the server's memory (#977).
 *
 * @param path the path that it asks for
 * @param userOf who has the session that `req` carries, or null if it has none
 * @param takeTurn waits until someone may send a body, or says that they may not
 * @returns both, or 'too many' if they may not, or 'too large' if the body is. The body is
 *          the raw bytes if it is a file's contents (#385), and otherwise the parsed JSON. It is undefined if there was none or it was
 *          malformed, which leaves it to the route to say what it wanted.
 *
 * N.B., bytes are returned even if there are none, because an empty file is a real thing to
 * save. Only a JSON request treats "no bytes" as "no body".
 */
export async function readRequest(
  req: IncomingMessage,
  path: string,
  userOf: (req: IncomingMessage) => Promise<string | null>,
  takeTurn: TakeTurn,
): Promise<{ userId: string | null; body: unknown } | 'too large' | 'too many'> {
  const userId = await userOf(req)
  if (userId === null) {
    await readAll(req, 0)
    return { userId, body: undefined }
  }
  if (!(await takeTurn(userId))) {
    await readAll(req, 0)
    return 'too many'
  }

  const isBytes = (req.headers['content-type'] ?? '').startsWith(OCTET_STREAM)
  // The history takes a version's text as a field.
  const hasContents = isBytes || path.includes('/history/files/')
  const raw = await readAll(req, hasContents ? MAX_CONTENTS_BYTES : MAX_FIELDS_BYTES)
  if (raw === undefined || (!isBytes && valuesIn(raw) > MAX_VALUES)) return 'too large'

  // The session can end while a body arrives, which can take minutes, also for an empty one.
  const { 'content-length': length = '0', 'transfer-encoding': encoding } = req.headers
  const hasBody = encoding !== undefined || length !== '0'
  return {
    userId: hasBody ? await userOf(req) : userId,
    body: isBytes ? new Uint8Array(raw) : parsed(raw),
  }
}

/** @returns how many values the JSON in `raw` has at most, without parsing it */
function valuesIn(raw: Buffer): number {
  let values = 1
  let isInString = false
  for (let i = 0; i < raw.length; i++) {
    const char = raw[i]
    if (char === QUOTE) isInString = !isInString
    else if (isInString && char === BACKSLASH) i++
    // Each value but the first follows one of these.
    else if (!isInString && (char === COMMA || char === OPEN_LIST || char === OPEN_OBJECT)) values++
  }
  return values
}

/** @returns the JSON in `raw`, or undefined if that is none */
function parsed(raw: Buffer): unknown {
  try {
    return JSON.parse(raw.toString('utf-8'))
  } catch {
    return undefined
  }
}
