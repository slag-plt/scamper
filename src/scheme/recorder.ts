import {
  CallDepthError,
  isList,
  noRange,
  ReportError,
  ScamperError,
  snapshot,
  Value,
} from '../lpm'

/** The most rows one recording keeps before it stops the run. */
export const MAX_RECORDED_ROWS = 1000

/** One evaluation of the recorded expression. */
export interface RecordedRow {
  /** The arguments of the call it happened in, as they were on entry. */
  args: Value[]
  /** The index of the row for the nearest enclosing call that has one. */
  parent?: number
  /** Whether the expression produced a value before the run ended. */
  finished: boolean
  /** That value, if it finished. */
  value?: Value
}

/**
 * Copies `v` as it is now, since the run goes on and may change it (#750). A
 * list cannot itself be changed, so one holding only atoms is kept as it is:
 * recursion over a list would otherwise copy all of it once per call.
 */
function keep(v: Value): Value {
  if (!isList(v)) return snapshot(v)
  for (let cur = v; cur !== null; cur = cur.tail) {
    if (typeof cur.head === 'object' && cur.head !== null) return snapshot(v)
  }
  return v
}

/** One call of the function around the recorded expression. */
interface Call {
  order: number
  args: Value[]
  parent?: Call
  finished: boolean
  value?: Value
}

/**
 * Notes every value an expression takes while a program runs.
 *
 * `recordingProgram` (see query.ts) wraps the expression and the function
 * around it in calls to one of these:
 *
 *     (lambda (n)
 *       (let ([##call## (enter n)])
 *         (leave ##call## ... (record (reach ##call##) <expression>) ...)))
 *
 * The methods are called by the running program, so they are arrow functions,
 * and each does nothing until `start` is called: the file's own calls are not
 * the ones being asked about.
 */
export class ValueRecorder {
  /** Whether recording began, i.e. the run got as far as the example. */
  started = false
  /** Whether the run was stopped for having filled every row. */
  full = false

  private calls = 0
  private current: Call | undefined
  private readonly reached: Call[] = []

  constructor(private readonly maxRows: number = MAX_RECORDED_ROWS) {}

  readonly start = (): Value => {
    this.started = true
    return undefined
  }

  /** Notes a call, and what it was called with. */
  readonly enter = (...args: Value[]): Value => {
    if (!this.started) return undefined
    this.current = {
      order: this.calls++,
      args: args.map(keep),
      parent: this.current,
      finished: false,
    }
    return this.current
  }

  /** Notes that a call is about to evaluate the expression. */
  readonly reach = (call: Value): Value => {
    if (call === undefined) return undefined
    if (this.reached.length >= this.maxRows) {
      this.full = true
      // The one error a program's own with-handler never catches.
      throw new ReportError(undefined, noRange)
    }
    this.reached.push(call as Call)
    return call
  }

  readonly record = (call: Value, value: Value): Value => {
    if (call !== undefined) {
      const c = call as Call
      c.finished = true
      c.value = keep(value)
    }
    return value
  }

  /**
   * Notes that a call is over. Returning to the call's own parent, rather than
   * to the parent of whichever call is current, skips any that a with-handler
   * abandoned.
   */
  readonly leave = (call: Value, value: Value): Value => {
    if (call !== undefined) this.current = (call as Call).parent
    return value
  }

  /** @returns what has been recorded so far, in the order the calls were made. */
  rows(): RecordedRow[] {
    const calls = [...this.reached].sort((a, b) => a.order - b.order)
    const index = new Map(calls.map((c, i) => [c, i]))
    return calls.map((c) => {
      let parent = c.parent
      while (parent !== undefined && !index.has(parent)) parent = parent.parent
      return {
        args: c.args,
        parent: parent && index.get(parent),
        finished: c.finished,
        value: c.value,
      }
    })
  }
}

/** Why a recording ended. */
export type RecordingEnd =
  | { tag: 'finished' }
  | { tag: 'full' }
  | { tag: 'timeout' }
  /**
   * Too many nested calls. Not simply an error, since recording can cause it:
   * a call being recorded has work left to do when it returns, so a tail call
   * takes up stack that it would not in the program itself.
   */
  | { tag: 'depth'; depth: number }
  | { tag: 'error'; message: string }

/** @returns why the run that reported `errors` ended. */
export function classifyRecordingRun(
  recorder: ValueRecorder,
  errors: readonly ScamperError[] | 'timeout',
): RecordingEnd {
  if (recorder.full) return { tag: 'full' }
  if (errors === 'timeout') return { tag: 'timeout' }
  const first = errors.at(0)
  if (first === undefined) return { tag: 'finished' }
  return first instanceof CallDepthError
    ? { tag: 'depth', depth: first.depth }
    : { tag: 'error', message: first.message }
}
