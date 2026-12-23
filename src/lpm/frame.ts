import type { Call } from './calls.js'
import * as L from './lang.js'
import { ICE } from './error.js'
import { Range, noRange } from './range.js'
import { mkLet, mkMatch } from './util.js'

/**
 * A block a frame is running and how far it has got. The block is the
 * compiled program's own, shared by every run, so nothing here writes to it.
 */
interface Cursor {
  blk: L.Blk
  /** The index of the next op to run. */
  pc: number
  /**
   * How many times the op at `pc` has already run: `let`'s count of bindings
   * assigned, `match`'s next branch. 0 for every other op.
   */
  idx: number
}

/**
 * A stack frame: the state of one function call, as a zipper over the
 * expression it is evaluating. `values` holds the results of the
 * sub-expressions already evaluated, behind the focus; the cursors hold the
 * ops still to run, ahead of it, as positions in the program's own blocks
 * rather than copies of them. A step moves the focus by one op, and since both
 * halves are kept, raise.ts can read the frame back as an expression at any
 * step (see `remainingOps`). See docs/language.md.
 */
export class Frame {
  name: string
  env: L.Env
  values: L.Value[]
  /** The blocks still running, innermost last; none is ever finished. */
  private cursors: Cursor[]
  /** The cursor the last `popInstr` read from, for `reenter`. */
  private lastCursor: Cursor | undefined
  /** The `idx` the op last popped ran with (see Cursor.idx). */
  opIdx = 0
  // N.B., the range of the Ap that invoked this frame's closure -- i.e.
  // where, in the *caller's* source, this call textually appears. Used to
  // recover a meaningful range for errors raised deep inside a contract
  // wrapper's own generated code (whose ops carry the wrapped
  // definition's range, not any real call site). noRange for the
  // synthetic per-statement frame beginProcessingBlk creates, which has no
  // caller of its own.
  callRange: Range
  // The call this frame is running, for an error to show with its arguments.
  // For library code it is the student's call that reached it, the one at
  // `callRange`, and `caller` is the call of the student's function that one
  // was written in. Both are carried along since a tail call discards the
  // frame that had them. Undefined for a statement's own frame.
  call?: Call
  caller?: Call
  // Where this frame's code came from (see L.CodeOrigin). Propagated from the
  // applied closure, so the tracer can keep a library/import call atomic and
  // library code can skip the contract checks of the functions it names.
  // 'user' for the synthetic per-statement frame and the student's own
  // closures.
  origin: L.CodeOrigin
  // The applied closure's `home` env, if any (see Closure.home). Propagated so
  // that a lambda created while this frame runs inherits the same home -- a
  // closure returned by a qualified-module function must still resolve the
  // module's siblings. Undefined for ordinary frames (dynamic fiber resolution).
  home?: L.Env
  // A reduction trace must not surface this frame's steps. Normally that is
  // just "not the student's code", but a tail call *replaces* its caller's
  // frame, so a replacement inherits a hidden caller's shield (see
  // Fiber.replaceFrame) -- otherwise a library function tail-calling a closure
  // spills the rest of that call into the trace (#478). Visibility only:
  // `origin` still says whose code this frame runs, which is what decides
  // contract checks and error ranges.
  hidden: boolean
  // The file an error raised under this frame points into: the imported file
  // whose source this frame's code was written in, or -- for a library frame,
  // which reports its caller's `callRange` rather than its own ops' ranges --
  // the file that call site is in. Undefined for the program's own file, which
  // is the one the editor is showing, so an error from it needs no file named
  // (see ScamperError.modName).
  modName?: string
  // Whatever a probe (see L.Probe) has noted about this call. A tail call hands
  // it to the frame that replaces this one (see Fiber.replaceFrame), which is
  // how a probe there can tell what it was called from.
  probed?: unknown

  constructor(
    name: string,
    env: L.Env,
    blk: L.Blk,
    callRange: Range = noRange,
    origin: L.CodeOrigin = 'user',
    home?: L.Env,
    modName?: string,
  ) {
    this.name = name
    this.env = env
    this.values = []
    this.cursors = []
    this.pushBlk(blk)
    this.callRange = callRange
    this.origin = origin
    this.home = home
    this.modName = modName
    this.hidden = origin !== 'user'
  }

  isFinished(): boolean {
    return this.cursors.length === 0
  }

  /**
   * True when nothing remains to run except `pop-scope` bookkeeping. Those
   * scopes belong to this frame, which a tail call is about to discard, so it
   * is safe to replace the frame (preserving tail-call optimization through
   * `let`/`match` bodies) rather than push a new one.
   */
  canTailCall(): boolean {
    return this.cursors.every((c) => {
      for (let i = c.pc; i < c.blk.length; i++) {
        if (c.blk[i].tag !== 'pop-scope') return false
      }
      return true
    })
  }

  /** Runs `blk` next, before whatever remains of the blocks already running. */
  pushBlk(blk: L.Blk) {
    if (blk.length > 0) {
      this.cursors.push({ blk, pc: 0, idx: 0 })
    }
  }

  /**
   * @returns the next op, moving the focus past it. The `idx` it runs with is
   *   left in `opIdx`.
   */
  popInstr(): L.Ops {
    const c = this.cursors.at(-1)
    if (c === undefined)
      throw new ICE(
        'Frame.popInstr',
        `Attempted to pop operation off frame ${this.name} when none remain`,
      )
    const op = c.blk[c.pc]
    this.opIdx = c.idx
    this.lastCursor = c
    c.pc++
    c.idx = 0
    if (c.pc === c.blk.length) {
      this.cursors.pop()
    }
    return op
  }

  /**
   * Puts the op last popped back to run again, with `idx` as its count: how
   * `let` moves to its next binding and `match` to its next branch, without
   * copying the op. Must come before anything the handler pushes.
   */
  reenter(idx: number) {
    const c = this.lastCursor
    if (c === undefined) {
      throw new ICE('Frame.reenter', 'no op has been popped to reenter')
    }
    // A cursor that popInstr just finished is no longer on the stack.
    if (c.pc === c.blk.length) {
      this.cursors.push(c)
    }
    c.pc--
    c.idx = idx
  }

  /**
   * @returns the ops still to run, the next one last, as raise.ts reads them.
   *   A `let` or `match` part-way through is a copy carrying its `idx`; every
   *   other op is the program's own.
   */
  remainingOps(): L.Ops[] {
    const ops: L.Ops[] = []
    for (const c of this.cursors) {
      for (let i = c.blk.length - 1; i > c.pc; i--) {
        ops.push(c.blk[i])
      }
      ops.push(withIdx(c.blk[c.pc], c.idx))
    }
    return ops
  }
}

/** @returns `op` with its cursor at `idx`: itself if `idx` is 0. */
function withIdx(op: L.Ops, idx: number): L.Ops {
  if (idx === 0) return op
  switch (op.tag) {
    case 'let':
      return mkLet(op.bindings, op.body, op.range, idx, op.provenance)
    case 'match':
      return mkMatch(op.branches, op.range, idx)
    default:
      throw new ICE('Frame.remainingOps', `a ${op.tag} op has no cursor`)
  }
}
