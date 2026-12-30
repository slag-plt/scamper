import type { Call } from './calls'
import { Blk, CodeOrigin, Env, Module, Prog, Stmt, UNBOUND, Value } from './lang'
import {
  DefineHandler,
  DispHandler,
  ExportHandler,
  ImportHandler,
  StmtExpHandler,
} from './handlers/stmt-handlers'
import { Frame } from './frame'
import { ICE, ScamperError, tooManyCallsMsg } from './error'
import { defaultMaxCallStackDepth } from './limits'
import { Range } from './range'
import {
  ApHandler,
  ApSpreadHandler,
  ClsHandler,
  HoleHandler,
  IfHandler,
  LetHandler,
  LitHandler,
  MatchHandler,
  PopHandlerHandler,
  ProbeHandler,
  PopScopeHandler,
  PushHandlerHandler,
  VarHandler,
} from './handlers/op-handlers'
import { mkAp, reportable } from './util'
import { builtinLibs } from './builtin-registry.js'
import type { FiberTraceStepper } from './raiser.js'

/**
 * A record of an installed exception handler (from a `with-handler` form). See
 * Fiber.handleError for how these are consumed on a raised ScamperError.
 */
export interface HandlerRecord {
  // frame-stack length to unwind to (the frame that installed the handler stays).
  frameDepth: number
  // the installing frame's value-stack length before the with-handler form began;
  // on error we reset the stack to this, dropping the handler, the guarded
  // function, and any partial results of the guarded computation.
  baseDepth: number
  handler: Value
}


export interface DisplayStep { tag: 'display' }
// `stmtValue` marks a statement that finished with a value its trace should
// show as its last step -- a `define`'s (#568) -- but which is not output, so a
// non-traced run still prints nothing for it.
export interface TraceStep { tag: 'trace'; stmtValue?: boolean }
export interface MinorStep { tag: 'minor' }
export interface YieldStep { tag: 'yield' }
// A fiber suspended mid-expression by a blocking primitive (see SuspendSignal).
// The scheduler runs `action`, then resumes the fiber with the resolved value
// (Fiber.resumeWithValue). `range` is where the suspending call was written, so
// that an error from `action` can be reported there (#342).
export interface BlockOnStep {
  tag: 'block-on'
  action: () => Promise<Value>
  range?: Range
  // The file `range` points into, if it is not the program's own (see
  // Frame.modName); carried alongside it for the same reason, as is the call.
  modName?: string
  call?: Call
}

export type StepResult =
  DisplayStep |
  TraceStep |
  MinorStep |
  YieldStep |
  BlockOnStep

export const displayStep: DisplayStep = { tag: 'display' }
export const traceStep: TraceStep = { tag: 'trace' }
export const stmtValueStep: TraceStep = { tag: 'trace', stmtValue: true }
/**
 * A step that is major only because it ended a frame (#737). Tag-identical to
 * `traceStep`, so everything that reads the tag treats the two alike; a
 * distinct object so the scheduler can recognise that its op was bookkeeping,
 * as cheap as a minor step's, and leave the quantum's clock unread after it.
 */
export const frameCompletedStep: TraceStep = { tag: 'trace' }
export const minorStep: MinorStep = { tag: 'minor' }
export const yieldStep: YieldStep = { tag: 'yield' }
export function blockOnStep(
  action: () => Promise<Value>,
  range?: Range,
  modName?: string,
  call?: Call,
): BlockOnStep {
  return { tag: 'block-on', action, range, modName, call }
}

// a fiber is a concurrent thread of execution
// not named thread because we can't multithread in javascript, but we can use async/await to achieve similar results
export class Fiber {
  topLevelEnv: Env
  frames: Frame[] = []
  lastResult: Value | null = null
  // Stack of installed exception handlers, innermost last. Pushed by the
  // push-handler op, popped by pop-handler (normal completion) or handleError
  // (on a raised error).
  handlerStack: HandlerRecord[] = []
  // What a call unfolds to, in a traced run alone (see FiberTraceStepper).
  unfold?: FiberTraceStepper['unfold']

  private prog: Stmt[]
  private currStmtIdx = 0
  private _isProcessingBlk = false
  private _maxCallStackDepth = defaultMaxCallStackDepth()
  private _ownCallStackDepth = false
  // The names this fiber's program has declared for export (the union across its
  // export statements), each with the range of its statement. Consulted only
  // when the fiber's top level is snapshotted as a module (getModule); a
  // program run for its own sake never exports.
  private exports = new Map<string, Range>()
  // The origin this fiber's code has (see CodeOrigin): 'builtin' for the
  // fibers that load a builtin library (src/lib/index.ts), 'import' for one
  // that loads a user's imported file (Scheduler), and 'user' -- the default
  // -- for the program itself. Stamped on each statement frame, and from
  // there onto every closure the statement builds (see ClsHandler).
  readonly closureOrigin: CodeOrigin
  // The file this fiber's program was read from, when that is a file the
  // student imported (Scheduler). Undefined for the program the editor is
  // showing and for the builtin libraries. Stamped on each statement frame,
  // and from there onto every closure the statement builds, so that an error
  // says which file its range is an offset into (see Frame.modName).
  readonly modName?: string

  constructor(
    prog: Prog,
    topLevelEnv: Env = Env.empty,
    closureOrigin: CodeOrigin = 'user',
    modName?: string,
  ) {
    this.prog = prog
    this.topLevelEnv = topLevelEnv
    this.closureOrigin = closureOrigin
    this.modName = modName
  }

  /**
   * Completes one execution step.
   * If the completed step also completes a statement, it will move on to the next statement.
   * @returns true if the step is a major step of execution, false if it's a minor step (e.g. variable loading)
   */
  step(): StepResult {
    // Most steps are an op of the statement already running, which is what
    // its handler below would do first anyway; going straight there saves
    // finding the statement again on every op.
    if (this._isProcessingBlk && this.frames.length > 0) {
      return this.stepFrame()
    }
    const currStmt = this.prog.at(this.currStmtIdx)
    if (!currStmt) {
      throw new ICE('Fiber.step', 'Attempted to step but no statements remain!')
    }
    switch (currStmt.tag) {
      case 'import':
        return ImportHandler(currStmt, this)
      case 'define':
        return DefineHandler(currStmt, this)
      case 'export':
        return ExportHandler(currStmt, this)
      case 'disp':
        return DispHandler(currStmt, this)
      case 'stmtexp':
        return StmtExpHandler(currStmt, this)
    }
  }

  /** Records the names of an export statement (see ExportHandler). */
  addExports(names: string[], range: Range) {
    names.forEach((name) => this.exports.set(name, range))
  }

  /**
   * @return the names this fiber's program declared for export, as a Module.
   *   This is what an `import` of the program sees. It may pass on a name that
   *   it imported. A program with no export statements exports nothing.
   * @throws ScamperError if it exports a name that is not defined
   */
  getModule(): Module {
    const mod = new Module()
    for (const [name, range] of this.exports) {
      const v = this.topLevelEnv.lookupFree(name)
      if (v === UNBOUND) {
        throw new ScamperError('Runtime', `Cannot export "${name}": it is not defined`, this.modName, range)
      }
      mod.registerValue(name, v)
    }
    // The importer only ever reads `mod.bindings`: the module's functions reach
    // its private names through their `home`.
    mod.allBindings = new Map(this.topLevelEnv.getTopLevel())
    mod.renderers = this.topLevelEnv.renderers
    return mod
  }

  /* Statement execution helper functions */
  advanceStmt() {
    this.frames = []
    this.currStmtIdx++
    this._isProcessingBlk = false
  }

  get isProcessingBlk() {
    return this._isProcessingBlk
  }

  isDone(): boolean {
    return this.currStmtIdx >= this.prog.length
  }

  /**
   * @returns the index of the statement currently executing. It advances
   * (via advanceStmt) exactly when a statement completes, so step mode watches
   * it to pause at statement boundaries.
   */
  get stmtIndex(): number {
    return this.currStmtIdx
  }

  /** @returns how many statements this fiber's program has. */
  get statementCount(): number {
    return this.prog.length
  }

  /**
   * @returns the statement at `index`, or undefined if there is none there.
   *   Unlike `lastStatement` this never throws: callers asking about a
   *   statement by index are reporting on one, not executing it.
   */
  statementAt(index: number): Stmt | undefined {
    return this.prog.at(index)
  }

  // TODO: this may be unnecessary later
  get lastStatement(): Stmt {
    const stmt = this.prog.at(this.currStmtIdx - 1)
    if (!stmt) {
      throw new ICE(
        'Fiber.lastStatement',
        `Attempted to get the last completed statement in fiber when none exist at index ${(this.currStmtIdx - 1).toString()}`,
      )
    }
    return stmt
  }

  // Populate the stack frames for a Blk statement, and set the isProcessingBlk flag to true
  beginProcessingBlk(expr: Blk) {
    this._isProcessingBlk = true

    // populate stack frames
    this.pushFrame(
      new Frame(
        `##stmt-${this.currStmtIdx.toString()}##`,
        this.topLevelEnv,
        expr,
        // No caller, so no call range; the origin is this fiber's, so a
        // closure a library's top-level statement builds is library code (see
        // ClsHandler, which reads the frame's origin rather than the fiber's).
        undefined,
        this.closureOrigin,
        // A module's closures keep to its own top level (see Closure.home).
        this.closureOrigin === 'user' ? undefined : this,
        this.modName,
      ),
    )
  }

  /* Stack frame helper functions */
  get currentFrame() {
    return this.frames.at(-1)
  }

  /**
   * @returns true iff a trace must not show where this fiber is. A hidden frame
   *   hides everything it calls, so one anywhere on the stack is enough.
   */
  isHidden(): boolean {
    return this.frames.some((f) => f.hidden)
  }

  /** How many frames this fiber may stack before pushFrame errors. */
  get maxCallStackDepth() {
    return this._maxCallStackDepth
  }

  /**
   * Whether that depth was asked for rather than taken from the default the
   * fiber was built with.
   *
   * What tells a chain of fibers -- a REPL's entries, a callback and the run
   * that registered it -- whether there is a choice to carry forward. Without
   * it, one that had merely inherited the session default would go on handing
   * that stale number down and a raised preference would never reach an open
   * REPL (#497).
   */
  get hasOwnCallStackDepth() {
    return this._ownCallStackDepth
  }

  /**
   * Sets this fiber's call stack limit, on behalf of
   * `set-maximum-recursion-depth!` (see FiberSignal). `n` is
   * validated by the primitive, so no check is repeated here.
   */
  setMaxCallStackDepth(n: number) {
    this._maxCallStackDepth = n
    this._ownCallStackDepth = true
  }

  pushFrame(frame: Frame) {
    if (this.frames.length >= this._maxCallStackDepth) {
      throw this.tooManyCalls(frame)
    }
    this.frames.push(frame)
  }

  /**
   * @param last the call there is no more room for
   * @returns the error that says so. It is about the student's function that has the most
   *   calls waiting, as the last one can be of any function that it uses, such as `map`.
   */
  private tooManyCalls(last: Frame): ScamperError {
    const waiting = new Map<string, Frame[]>()
    for (const frame of [...this.frames, last]) {
      const name = frame.origin === 'builtin' ? undefined : reportable(frame.name)
      if (name === undefined) continue
      const calls = waiting.get(name)
      if (calls === undefined) waiting.set(name, [frame])
      else calls.push(frame)
    }
    // One call alone is not of a function that calls itself.
    let most: Frame[] = []
    for (const calls of waiting.values()) {
      if (calls.length > Math.max(1, most.length)) most = calls
    }
    const call = most.at(-1)
    const { callModName, callRange } = call ?? last
    return new ScamperError(
      'Runtime',
      tooManyCallsMsg(call?.name, this._maxCallStackDepth),
      callModName,
      callRange,
    )
  }

  popFrame() {
    this.frames.pop()
  }

  replaceFrame(frame: Frame) {
    // A tail call discards the caller's frame, so if that frame was hiding the
    // trace, the shield goes with it unless the replacement carries it on
    // (#478). One-way: a hidden frame's replacement is hidden, never the
    // reverse, or a student tail-calling `map` would drag `map` into view.
    frame.hidden ||= this.currentFrame?.hidden ?? false
    frame.probed = this.currentFrame?.probed
    this.popFrame()
    this.pushFrame(frame)
  }

  hasFramesRemaining() {
    return this.frames.length > 0
  }

  /**
   * @returns the output of the current frame
   * @throws if the frame was completed in a bad state
   */
  private completeCurrentFrame() {
    const currFrame = this.currentFrame
    if (!currFrame) {
      throw new ICE(
        'Fiber.completeCurrentFrame',
        'Attempted to complete a frame when none remain',
      )
    }
    if (currFrame.values.length !== 1) {
      throw new ICE(
        'Fiber.stepFrame',
        `Frame must finish with exactly one value on the stack, finished with ${currFrame.values.length.toString()} instead`,
      )
    }
    const ret = currFrame.values.pop()
    this.popFrame()
    if (this.hasFramesRemaining()) {
      this.currentFrame.values.push(ret)
    } else {
      this.lastResult = ret
    }
  }

  /**
   * Attempts to recover from a raised runtime error using the innermost
   * installed exception handler (from a `with-handler` form). Unwinds the frame
   * stack back to the installing frame, discards the failed sub-computation, and
   * schedules the handler applied to the error's message string.
   * @returns true if a handler caught the error (execution should resume), false
   *          if no handler was installed (the caller should report the error).
   */
  handleError(e: ScamperError): boolean {
    const rec = this.handlerStack.pop()
    if (rec === undefined) {
      return false
    }
    // Discard the failed sub-computation's frames, landing back on the frame
    // that installed the handler.
    this.frames.length = rec.frameDepth
    const target = this.currentFrame
    if (target === undefined) {
      throw new ICE(
        'Fiber.handleError',
        'Handler unwound past the bottom of the frame stack',
      )
    }
    // Discard the rest of the guarded computation's ops, up to and including the
    // matching pop-handler. The error may have been raised partway through the
    // guarded region (e.g. during argument evaluation), so the next op is not
    // necessarily pop-handler. A later, not-yet-evaluated argument can itself be a
    // nested with-handler whose push-handler/pop-handler are still ahead in the op
    // stream, so balance them: skip past any nested push/pop-handler pair and stop
    // only at the pop-handler that closes THIS form. (Frame.popInstr ICEs if we
    // exhaust the frame without finding it, which would be a real invariant break.)
    let depth = 0
    let pending = target.popInstr()
    while (pending.tag !== 'pop-handler' || depth > 0) {
      if (pending.tag === 'push-handler') {
        depth++
      } else if (pending.tag === 'pop-handler') {
        depth--
      }
      pending = target.popInstr()
    }
    // Drop the handler, the guarded function, and anything the failed computation
    // left, so the stack is exactly as it was before the with-handler form began.
    target.values.length = rec.baseDepth
    // Apply the handler to the error's message string: its result becomes the
    // form's value. An op of the frame, not a call made here, so that the next
    // step makes the call as it does any other: it reports or handles an error
    // from it, waits for a blocking native, and completes the frame (#848).
    target.values.push(rec.handler, e.message)
    target.pushBlk([mkAp(1)])
    return true
  }

  /**
   * Resumes a fiber suspended mid-expression by a blocking primitive (see
   * SuspendSignal / BlockOnStep), delivering `value` as the suspended
   * primitive-call's result. Mirrors exactly what applyFn's JsFunction branch
   * (push the result) plus stepFrame's post-op finalize (complete the frame if
   * it is now finished) would have done had the primitive returned synchronously.
   *
   * @returns `frameCompletedStep` if the resume completed a frame -- the call
   *          becoming its value in the caller, which a trace renders as a
   *          reduction (#737) -- and `traceStep` otherwise, as applyFn's
   *          JsFunction branch returns after pushing a native's result. The
   *          call is a reduction either way: a natively checked contract
   *          leaves no wrapper frame for the resume to complete (#734).
   */
  resumeWithValue(value: Value): StepResult {
    const frame = this.currentFrame
    if (frame === undefined) {
      throw new ICE(
        'Fiber.resumeWithValue',
        'Attempted to resume a fiber with no current frame',
      )
    }
    frame.values.push(value)
    if (frame.isFinished()) {
      this.completeCurrentFrame()
      return frameCompletedStep
    }
    return traceStep
  }

  /**
   * Steps through one operation in the current frame.
   * @returns true if the step was a major step, false if it was a minor step
   */
  stepFrame(): StepResult {
    const frame = this.currentFrame
    if (!frame) {
      throw new ScamperError(
        'Runtime',
        'Attempted to step stack frame when none exist!',
      )
    }

    // handle op and save if it was a major step or not
    const currOp = frame.popInstr()
    let isMajorStep: StepResult
    switch (currOp.tag) {
      case 'lit':
        isMajorStep = LitHandler(currOp, frame, this)
        break
      case 'var':
        isMajorStep = VarHandler(currOp, frame, this)
        break
      case 'cls':
        isMajorStep = ClsHandler(currOp, frame, this)
        break
      case 'ap':
        isMajorStep = ApHandler(currOp, frame, this)
        break
      case 'match':
        isMajorStep = MatchHandler(currOp, frame, this)
        break
      case 'let':
        isMajorStep = LetHandler(currOp, frame, this)
        break
      case 'if':
        isMajorStep = IfHandler(currOp, frame, this)
        break
      case 'hole':
        isMajorStep = HoleHandler(currOp, frame, this)
        break
      case 'pop-scope':
        isMajorStep = PopScopeHandler(currOp, frame, this)
        break
      case 'ap-spread':
        isMajorStep = ApSpreadHandler(currOp, frame, this)
        break
      case 'push-handler':
        isMajorStep = PushHandlerHandler(currOp, frame, this)
        break
      case 'pop-handler':
        isMajorStep = PopHandlerHandler(currOp, frame, this)
        break
      case 'probe':
        isMajorStep = ProbeHandler(currOp, frame, this)
        break
    }

    // Not `frame`: the op may have pushed a frame, or a tail call replaced it.
    if (this.currentFrame.isFinished()) {
      this.completeCurrentFrame()
      // Completing a frame is a call becoming its value in the caller, and
      // that reduction is only visible once the frame is gone -- so a
      // frame-ending step is major even when its own op was bookkeeping
      // (#737). Without this a trace loses the step for any library function
      // with an optional parameter whose wrapper runs (its contract is not
      // checked natively, #734), since the wrapper binds each optional with a
      // `let` and so ends on a minor `pop-scope`.
      //
      // The guard only avoids downgrading a step that is already major; the
      // op handlers above cannot hand back `display`, `block-on` or `yield`
      // here, which reach the scheduler by other routes.
      if (isMajorStep.tag === 'minor') {
        isMajorStep = frameCompletedStep
      }
    }
    return isMajorStep
  }

  /** @returns the imports in this fiber's program. */
  imports() {
    return this.prog.filter((s) => s.tag === 'import')
  }

  /** Whether any of the program ran: none does if one of its imports fails. */
  get hasStarted(): boolean {
    return this.isDone() || this.currStmtIdx > 0 || this.hasFramesRemaining()
  }

  /* Module importing helper functions */
  loadModule(
    name: string,
    kind: 'builtin' | 'file',
    alias?: string,
  ): StepResult {
    const mod = kind === 'builtin' ? builtinLibs.get(name) : this.topLevelEnv.files.get(name)
    if (mod === undefined) {
      throw kind === 'builtin'
        ? new ScamperError('Runtime', `No such built-in library: ${name}`)
        : new ICE('Fiber.loadModule', `"${name}" was not loaded before the program ran`)
    }
    // TODO: for simplicity's sake, we assume that all built-in libs
    // initializers have been invoked already. The only built-in lib
    // with an initializer at this point is the music lib, so we might
    // want to remove initializers altogether and do something for
    // the music lib instead.
    // A qualified import (alias set) binds the module under its alias so it
    // is reachable only as `alias.member`; otherwise it injects unqualified.
    this.topLevelEnv =
      alias !== undefined
        ? this.topLevelEnv.extendWithQualifiedImport(alias, mod)
        : this.topLevelEnv.extendWithImport(mod)
    return traceStep
  }
}
