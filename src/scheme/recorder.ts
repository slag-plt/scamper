import type { Fiber } from '../lpm/fiber.js'
import type { Frame } from '../lpm/frame.js'
import {
  isList,
  noRange,
  ProbeFn,
  ReportError,
  ScamperError,
  snapshot,
  Value,
} from '../lpm'
import { namedMessage } from '../lpm/named-message.js'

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
  reached: boolean
  finished: boolean
  value?: Value
}

/**
 * Notes every value an expression takes while a program runs.
 *
 * `recordingProgram` (see query.ts) sets these methods as probes on the
 * expression and on the body of the function around it. The program itself is
 * not changed. Each does nothing until `start`: the file's own calls are not
 * the ones being asked about.
 */
export class ValueRecorder {
  /** Whether recording began, i.e. the run got as far as the example. */
  started = false
  /** Whether the run was stopped for having filled every row. */
  full = false

  private calls = 0
  private readonly reached: Call[] = []

  constructor(private readonly maxRows: number = MAX_RECORDED_ROWS) {}

  readonly start: ProbeFn = () => {
    this.started = true
  }

  /** Before the function's body: notes a call, and what it was called with. */
  readonly enter: ProbeFn = (frame, fiber) => {
    if (!this.started) return
    const call: Call = {
      order: this.calls++,
      // Nothing has run yet, so the innermost scope is the parameters', and
      // unlike a let's it has no holes.
      args: ((frame.env.scope?.values ?? []) as Value[]).map(keep),
      parent: callAround(frame, fiber),
      reached: false,
      finished: false,
    }
    frame.probed = call
  }

  /** Before the expression. */
  readonly reach: ProbeFn = (frame) => {
    const call = frame.probed as Call | undefined
    if (call === undefined) return
    if (this.reached.length >= this.maxRows) {
      this.full = true
      // The one error a program's own with-handler never catches.
      throw new ReportError(undefined, noRange)
    }
    call.reached = true
    this.reached.push(call)
  }

  /** After the expression, whose value is then on top of the frame's stack. */
  readonly record: ProbeFn = (frame) => {
    const call = frame.probed as Call | undefined
    if (call === undefined) return
    call.finished = true
    call.value = keep(frame.values.at(-1))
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

/** @returns the call that the one starting in `frame` was made from. */
function callAround(frame: Frame, fiber: Fiber): Call | undefined {
  const replaced = frame.probed as Call | undefined
  if (replaced !== undefined) {
    // A tail call, which ended the call that made it. If that never got to the
    // expression it has no row, so don't keep it: a loop makes many of them.
    return replaced.reached ? replaced : replaced.parent
  }
  const around = fiber.frames.findLast((f) => f.probed !== undefined)
  return around?.probed as Call | undefined
}

/** Why a recording ended. */
export type RecordingEnd =
  | { tag: 'finished' }
  | { tag: 'full' }
  | { tag: 'timeout' }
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
  return { tag: 'error', message: namedMessage(first) }
}
