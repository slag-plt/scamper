import { ScamperError, SuspendSignal } from './error.js'
import type { Frame } from './frame.js'
import type { Value } from './lang.js'
import MessageRenderer from './renderers/message.js'
import { isClosure, isJsFunction } from './util.js'

/** A call: what was applied, and the values it was applied to. */
export interface Call {
  fn: Value
  args: Value[]
}

/** The most characters of one argument, and of a whole call, that are shown. */
const MAX_ARG_LENGTH = 60
const MAX_CALL_LENGTH = 200

/**
 * @returns `v` as it reads inside a call: a procedure by its name, or as a
 *          `lambda` if it has none, and anything else as its value. Undefined
 *          for an internal native, which no student wrote a call to.
 */
function renderPart(v: Value): string | undefined {
  if (!isClosure(v) && !isJsFunction(v)) {
    return MessageRenderer.renderUpTo(MAX_ARG_LENGTH, v)
  }
  if (v.name && !v.name.startsWith('##')) return v.name
  if (!isClosure(v)) return undefined
  const rest = v.restParam === undefined ? [] : ['&', v.restParam]
  return `(lambda (${[...v.params, ...rest].join(' ')}) ...)`
}

/** @returns `call` as code, or undefined if it would say nothing. */
function renderCall({ fn, args }: Call): string | undefined {
  const head = renderPart(fn)
  // The library's `(error "...")` would only repeat the message.
  const isError =
    head === 'error' && (!isClosure(fn) || fn.origin === 'builtin') &&
    args.length === 1 && typeof args[0] === 'string'
  if (head === undefined || isError) return undefined
  const text = `(${[head, ...args.map((v) => renderPart(v) ?? '...')].join(' ')})`
  return text.length > MAX_CALL_LENGTH ? `${text.slice(0, MAX_CALL_LENGTH)}…` : text
}

/**
 * Records on an error raised in `frame` the calls it happened in, unless it
 * has them: the one it points to, and the one of the student's function around
 * it, e.g. `in (string-upcase 5), called in (shout 5)`. They are kept as text,
 * so that a vector changed later still shows as it was.
 *
 * @param call the call `frame` was making, if that is what failed. Library code
 *        reports the student's call that reached it instead (see Frame.call).
 */
export function noteCalls(e: unknown, frame: Frame, call?: Call): void {
  if (e instanceof SuspendSignal) {
    e.call ??= call
  } else if (e instanceof ScamperError && e.calls === undefined) {
    const shown =
      frame.origin === 'builtin' ? [frame.call, frame.caller] : [call, frame.call]
    const texts = shown
      .map((c) => c && renderCall(c))
      .filter((text) => text !== undefined)
    if (texts.length > 0) e.calls = `in ${texts.join(', called in ')}`
  }
}
