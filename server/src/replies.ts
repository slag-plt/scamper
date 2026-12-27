// What the routes answer with, whatever they are about.

import type { Readable } from 'node:stream'

/** A reply, with the status to send it under. A body of undefined sends none. */
export interface ApiResponse {
  status: number
  body?: unknown
  /**
   * Raw bytes to send as `application/octet-stream` instead of a JSON body.
   *
   * How a file's contents travel (#385). A user's files are not all text, and
   * wrapping bytes in JSON would mean base64 -- a third more traffic, four
   * copies of a multi-megabyte payload per request, and an encoding no layer
   * could tell from the filename without guessing.
   */
  bytes?: Uint8Array
  /**
   * Something compressed with gzip, to send while it is being made. If it fails, the reply
   * breaks off, and does not look like a whole one.
   */
  gzip?: Readable
}

/** @returns the string at `key` in `body`, or undefined if it is not one */
export function field(body: unknown, key: string): string | undefined {
  if (typeof body !== 'object' || body === null) return undefined

  const value = (body as Record<string, unknown>)[key]
  return typeof value === 'string' ? value : undefined
}

/** The longest name that a project or a lab can have, as in the database. */
const MAX_NAME = 255

export const NEEDS_NAME = `\`name\` has to be 1 to ${MAX_NAME.toString()} characters long`

/** @returns the name for a project or a lab in `body`, or undefined if there is no good one */
export function nameIn(body: unknown): string | undefined {
  const name = field(body, 'name')?.trim()
  return name === undefined || name === '' || name.length > MAX_NAME ? undefined : name
}

/** @returns the 400 reply for a request whose body is missing a field */
export function badRequest(message: string): ApiResponse {
  return { status: 400, body: { error: message } }
}

/** @returns the 405 reply for a known path under an unsupported method */
export function methodNotAllowed(method: string): ApiResponse {
  return { status: 405, body: { error: `Method not allowed: ${method}` } }
}
