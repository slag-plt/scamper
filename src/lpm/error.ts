import { Range, isNoRange, rangeToString } from './range.js'
import type { Call } from './calls'
import type { Fiber } from './fiber'
import type { Value } from './lang'

/**
 * Phases of scamper execution, used for the purposes of error reporting. `Stopped`
 * is not an error: it says in the output that someone stopped the run.
 */
type Phase = 'Parser' | 'Runtime' | 'Docstring' | 'Stopped'

/** Errors that arise during Scamper compilation and execution. */
export class ScamperError extends Error {
  phase: Phase
  /**
   * The file `range` is an offset into, when that is not the program the
   * student is looking at -- an imported file, most often (#557). Undefined
   * means the open document, so a consumer that places a range in it (the
   * editor's diagnostics) must place a located error only when this is unset,
   * and name the file instead when it is set.
   */
  modName?: string
  range?: Range
  source?: string
  /** The calls a runtime error happened in, in words. See noteCalls. */
  calls?: string

  constructor(
    phase: Phase,
    msg: string,
    modName?: string,
    range?: Range,
    source?: string,
  ) {
    super(msg)
    this.phase = phase
    this.modName = modName
    this.range = range
    this.source = source
  }

  toString(): string {
    const loc =
      this.range && !isNoRange(this.range) ? rangeToString(this.range) : ''
    // Space-separated so a file and a location read as two things -- without
    // it, `m.scm` and `1:40-1:49` run together into `m.scm1:40-1:49`.
    const detail = [this.modName ?? '', loc].filter((p) => p.length > 0).join(' ')
    const src = this.source ? `(${this.source}) ` : ''
    const kind = this.phase === 'Stopped' ? this.phase : `${this.phase} error`
    return `${kind}${detail.length > 0 ? ' [' + detail + ']' : ''}: ${src}${this.unnamedMessage()}`
  }

  /**
   * @returns the message without the name of `source` at its start, where most
   * natives put it (#685). What a student gives `error` is left as it is.
   */
  private unnamedMessage(): string {
    const { message, source } = this
    if (source === undefined || source === 'error') return message
    const name = `${source}: `
    return message.startsWith(name) ? message.slice(name.length) : message
  }

  /**
   * @returns a copy of this error with its source range removed, so its
   * rendered form omits the `[line:col-...]` location. Lets tests assert on
   * error messages without coupling to (fragile) source line numbers.
   */
  stripRange(): ScamperError {
    const e = new ScamperError(this.phase, this.message, this.modName, undefined, this.source)
    e.calls = this.calls
    return e
  }
}

/** How an arity requirement bounds the number of arguments a call may pass. */
export type ArityBound = 'exactly' | 'at least' | 'at most'

/**
 * @param n a number of arguments.
 * @returns the noun agreeing with it, "argument" or "arguments". Shared so
 *          every arity message pluralises the same way (#684); the struct
 *          constructor's check has its own message shape and so does not reuse
 *          {@link arityMismatchMsg}, but it can still borrow the word.
 */
export function argumentNoun (n: number): string {
  return n === 1 ? 'argument' : 'arguments'
}

/**
 * The message both arity checks raise -- the closure check in op-handlers.ts and
 * the optional-argument check in src/js/runtime -- so the two cannot drift. The
 * noun comes from {@link argumentNoun}, which the struct constructor's own
 * message shares. `exactly` contributes no words of its own: "expected 2
 * arguments" is how a fixed arity has always read.
 *
 * @param expected the number of arguments `bound` qualifies.
 * @param given how many the call actually passed.
 */
export function arityMismatchMsg (
  bound: ArityBound,
  expected: number,
  given: number,
): string {
  const qualifier = bound === 'exactly' ? '' : `${bound} `
  return `expected ${qualifier}${expected} ${argumentNoun(expected)}, received ${given}`
}

/**
 * @param name the function with the most calls waiting, if it has a name
 * @param limit how many calls can wait
 */
export function tooManyCallsMsg (name: string | undefined, limit: number): string {
  return `${name ?? 'A function'} kept calling itself until ${limit.toLocaleString('en-US')} ` +
    'calls were generated. Check whether the function has an infinite loop.'
}

/** Internal compiler errors arise due to bugs in Scamper. */
export class ICE extends Error {
  funcName: string

  constructor(funcName: string, msg: string) {
    super(msg)
    this.funcName = funcName
  }

  toString(): string {
    return `ICE (${this.funcName}): ${this.message}\n${this.stack ?? ''}`
  }
}

// TODO: likely deprecated after fiber change
export class SubthreadErrors extends Error {
  errors: ScamperError[]
  constructor(errors: ScamperError[]) {
    const msg = errors.map((e) => e.toString()).join(' ')
    super(msg)
    this.errors = [...errors]
  }
}

/**
 * Thrown by a blocking library primitive to suspend the currently-running fiber
 * while the scheduler performs an asynchronous action; the fiber then resumes
 * with the action's resolved value pushed as the primitive call's return value
 * (see Scheduler's `block-on` handling and Fiber.resumeWithValue). This is
 * control flow, NOT an error -- it is caught by the scheduler before any error
 * handling and is never surfaced to the user.
 */
export class SuspendSignal extends Error {
  /**
   * Where the suspending call was written. A primitive throws this signal with
   * no range -- it has no idea -- and `applyFn` fills it in on the way out,
   * with the same call site it would have given a synchronously-thrown error.
   * The scheduler then attaches it to whatever the action rejects with, which
   * is otherwise raised far from the call and arrives unlocated (#342).
   */
  range?: Range

  /** The file `range` points into, if not the program's own. See Frame.modName. */
  modName?: string

  /** The suspending call itself, for the same reason. See noteCalls. */
  call?: Call

  constructor(public action: () => Promise<Value>) {
    // Extends Error only so that `throw` of it is a throw of an error, which is
    // what every linter and every reader expects; it is still control flow, and
    // both catch sites (Scheduler.stepTask, applyFn) test for it before they
    // test for anything else, so nothing that handles errors ever sees one.
    super('a blocking primitive suspended the fiber')
  }
}

/**
 * Thrown by a library primitive to change the running fiber, such as by
 * `set-maximum-recursion-depth!`. A primitive has no handle on its fiber, so the
 * change travels out to `applyFn` -- the runtime's single native-invocation site,
 * which does hold the fiber -- and is made there. The call returns void. Like
 * SuspendSignal this is control flow, NOT an error: it is tested for before any
 * error handling and never surfaces to the user.
 */
export class FiberSignal extends Error {
  constructor(public change: (fiber: Fiber) => void) {
    // Extends Error only so that `throw` of it is a throw of an error, which is
    // what every linter and every reader expects.
    super('a primitive changed its fiber')
  }
}
