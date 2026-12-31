import { ErrorChannel, FiberSignal, ICE, OutputChannel, Range, rangesEqual, ReportError, ScamperError, SuspendSignal, Value } from '.'
import { noteCalls } from './calls'
import {
  blockOnStep,
  Fiber,
  frameCompletedStep,
  minorStep,
  StepResult,
} from './fiber'
import { programRenderers } from './program-renderers.js'
import { loadImports } from './load.js'
import { FiberTraceStepper } from './raiser.js'
import { schedulerYield } from './scheduler-yield.js'
import { mkTraceOutput, mkTraceStart } from './trace/index.js'

const DEFAULT_REFRESH_RATE = 60

///// Scheduler Tasks //////////////////////////////////////////////////////////

export type SchedulerId = string

let nextId = 0

/**
 * @returns an id that nothing else in this page has. It is a counter, since
 *          `crypto.randomUUID` is only there on a page that is secure, and programs run on
 *          others too: a reading at http://, or an IDE without storage (#915).
 */
export function newSchedulerId(): SchedulerId {
  return `run-${(nextId++).toString()}`
}

// How far a paused step-mode run advances when resumed: one user-visible
// reduction, to the next statement boundary, or to completion.
export type StepMode = 'step' | 'statement' | 'all'

interface BaseSchedulerTask {
  id: SchedulerId
  // The run that spawned this task, for a task that is not a run of its own:
  // the module fiber of a file import, which the importer waits on. Its id is
  // minted inside the scheduler and nobody outside ever learns it, so this is
  // what lets a cancel naming the *run* reach it as well (#578).
  parent?: SchedulerId
  // The run that this task works for, for a task that is not a run of its own:
  // a file being imported, or a callback. What it calls belongs to that run too.
  run?: SchedulerId
  fiber: Fiber
  err: ErrorChannel
  // Called once its imports have loaded, before its first statement runs.
  onStart?: () => void
  onComplete?: () => void
  // Called when the run dies of a non-Scamper failure -- an ICE, or a genuine
  // bug in the runtime. The scheduler loop runs detached, so without this such
  // an error surfaces only as an unhandled rejection and `onComplete` never
  // fires, leaving the task's owner waiting forever. A task that omits it keeps
  // the old behavior: the error is rethrown out of the loop.
  onFatal?: (e: unknown) => void
}

export interface DisplayTask extends BaseSchedulerTask {
  out: OutputChannel
  isTracing: boolean
  /**
   * The program's source text, so output can be captioned with the statement
   * that produced it (statements carry ranges, not the text they span).
   * Absent for a task whose channel does not want captions.
   */
  src?: string
  // Step mode: the run pauses ("parks") after each user-visible reduction,
  // awaiting a step()/resume() call. `stepper` renders each step (set by Scamper
  // whenever tracing) -- see FiberTraceStepper.
  stepping?: boolean
  stepper?: FiberTraceStepper
}

export type QueryTask = BaseSchedulerTask

export type SchedulerTask = DisplayTask | QueryTask

/** Where a run was when it was stopped: the statement that was running. */
export interface StopPlace {
  range: Range
  /** The statement as it was written, if the run has its source. */
  source?: string
  /** The file that the statement is in, if it is one that the program imports. */
  modName?: string
}

// A parked step-mode task, keyed by SchedulerId in `steppingGates`: it is NOT in
// the run queue while parked (mirrors how block-on pulls a task out). `resolve`
// wakes any pending resume() awaiter when the task next parks or completes.
interface SteppingGate {
  task: DisplayTask
  mode: StepMode
  resolve: () => void
  // The fiber's statement index as of the last step, so 'statement' mode can
  // detect when a statement completes (the index advances).
  lastStmtIdx: number
  // True only while the task is parked at a reduction (not in the run queue and
  // not mid-block-on). Guards wakeGate so a running or async-suspended task is
  // never re-scheduled onto the queue twice.
  parked: boolean
}

// A step that ended a burst for `processStepResult` to handle; see runBurst.
interface PendingStep {
  task: SchedulerTask
  stepResult: StepResult | undefined
}

////////////////////////////////////////////////////////////////////////////////

/**
 * How many LPM ops run between checks of the execution quantum. See
 * `runBurst`.
 */
const OPS_PER_CLOCK_CHECK = 256

export class Scheduler {
  // invariant: tasks should ONLY contain non-completed fibers.
  // initialization: tasks is initially empty, so vacuously true.
  // maintenance:
  // - schedule disallows pushing completed fibers
  // - execute should remove tasks that complete during the loop.
  private tasks: SchedulerTask[] = []
  // Parked step-mode tasks, keyed by id. A parked task lives here, not in `tasks`.
  private steppingGates = new Map<SchedulerId, SteppingGate>()
  // Tasks waiting for an async action, keyed by id: a blocking primitive's
  // promise, or the load of a program's imports. Like a parked task, one is not
  // in `tasks`; unlike one, it may also have a gate, since a step-mode run can
  // suspend mid-burst. Stopping a task takes it out of here, and the action,
  // which cannot be called off, asks `isSuspended` before it does anything more.
  private suspensions = new Map<SchedulerId, SchedulerTask>()
  // Traced tasks that have already emitted their opening line. Cleared when the
  // task ends.
  private tracesStarted = new Set<SchedulerId>()
  // The next statement index each task has still to caption with its source.
  // Captions run in program order and each statement gets exactly one, so a
  // statement emitting ten reductions is captioned once, and one emitting
  // nothing is captioned all the same. Cleared when the task ends.
  private nextCaption = new Map<SchedulerId, number>()
  // The task whose fiber is stepping right now, or undefined between steps.
  // A library function running inside a step uses this to find out which run it
  // belongs to, so a callback it registers is tied to that run rather than to
  // whichever program happened to start last (#375).
  private steppingTask: SchedulerTask | undefined
  // allows for resuming execution
  private currTaskIdx = 0
  private timeQuantum: number = 1000 / DEFAULT_REFRESH_RATE
  // The `execute` loop that is live, or null when none is. Each loop holds its
  // own token and tests it by identity, so a loop retired by a pause cannot
  // wake from an await, consult a *later* loop's liveness, and keep stepping
  // the queue alongside it (#510). A symbol rather than an AbortController:
  // nothing here is interruptible mid-step, so there is no signal to observe,
  // and the per-run controller in scamper.ts is a different thing entirely.
  private currentLoop: symbol | null = null

  /**
   * @returns the task whose fiber is stepping, or undefined if called from
   *          outside a step -- a DOM callback or timer, say.
   *
   * What lets a library function registering a long-lived handler capture the
   * run it belongs to (#375). See `currentRun` in src/lpm/spawn.ts.
   */
  currentTask(): SchedulerTask | undefined {
    return this.steppingTask
  }

  /** Puts a task whose imports are loaded on the run queue. */
  private enqueue(task: SchedulerTask): void {
    if (task.fiber.isDone()) {
      throw new ICE(
        'Scheduler.schedule',
        'Scheduling invariant violated: scheduling completed fibers is disallowed!',
      )
    }
    if (isDisplayTask(task) && task.isTracing) {
      task.fiber.unfold = task.stepper?.unfold
    }
    this.tasks.push(task)
    this.resumeExecution()
  }

  /**
   * Starts a program: loads the files that it imports, then schedules it. It is
   * suspended until they are in, so stopping it stops the load as well. If one
   * of its imports fails, the program ends without running.
   */
  schedule(task: SchedulerTask): void {
    if (isDisplayTask(task) && task.stepping) {
      this.steppingGates.set(task.id, {
        task,
        mode: 'step',
        // Nothing is waiting yet; resume() installs the real one.
        resolve: () => {
          /* no awaiter */
        },
        lastStmtIdx: task.fiber.stmtIndex,
        parked: false,
      })
    }
    if (task.fiber.imports().length === 0) {
      task.onStart?.()
      this.enqueue(task)
      return
    }
    this.suspensions.set(task.id, task)
    loadImports(task.fiber, {
      err: task.err,
      cancelled: () => !this.isSuspended(task),
      run: (module) => this.runModule(module, task),
    }).then(
      (loaded) => {
        if (!this.isSuspended(task)) return
        if (loaded) {
          task.onStart?.()
          this.resumeOrComplete(task)
        } else {
          this.dropTask(task)
          task.onComplete?.()
        }
      },
      (e: unknown) => {
        if (this.isSuspended(task)) this.failTask(task, e)
      },
    )
  }

  /** Runs a file that `importer` needs. @returns whether it ran without an error */
  private runModule(fiber: Fiber, importer: SchedulerTask): Promise<boolean> {
    return new Promise((resolve, reject) => {
      let ok = true
      this.enqueue({
        id: newSchedulerId(),
        // Tied to the importer, so that a stop reaches the module too (#578).
        parent: importer.id,
        run: importer.run ?? importer.id,
        fiber,
        err: {
          report: (e) => {
            ok = false
            importer.err.report(e)
          },
        },
        onComplete: () => { resolve(ok) },
        onFatal: reject,
      })
    })
  }

  /**
   * Stops the run `id` names, along with every task it spawned -- an import's
   * module fiber, and whatever that module imported in turn. The statement that
   * was running still gets its caption.
   *
   * Nothing is reported: a stop is not an error, and only whoever asks for it
   * knows what there is to say.
   *
   * @returns where the run was, or undefined if there is none, or nothing of it
   *          has run yet
   */
  cancelTask(id: SchedulerId): StopPlace | undefined {
    const wasPaused = this.wasPaused()
    this.pauseExecution()
    const place = this.placeOf(id)
    const task = this.findTask(id)
    if (task !== undefined && isDisplayTask(task) && task.fiber.hasStarted) {
      this.captionUpTo(task, task.fiber.stmtIndex)
    }
    this.cancelOne(id)
    if (!wasPaused) {
      this.resumeExecution()
    }
    return place
  }

  /**
   * @returns the task `id` names, wherever it is: parked in a gate, suspended on
   *          an async action, or on the run queue
   */
  private findTask(id: SchedulerId): SchedulerTask | undefined {
    return (
      this.steppingGates.get(id)?.task ??
      this.suspensions.get(id) ??
      this.tasks.find((t) => t.id === id)
    )
  }

  /** @returns the statement that the run `id` is in, if any has started */
  private placeOf(id: SchedulerId): StopPlace | undefined {
    const task = this.findTask(id)
    if (task === undefined) return undefined
    // Before a program starts, the files that it imports run.
    const imported = this.childrenOf(id).at(0)
    if (imported !== undefined) return this.placeOf(imported)
    const { fiber } = task
    const stmt = fiber.hasStarted ? fiber.statementAt(fiber.stmtIndex) : undefined
    return stmt && {
      range: stmt.range,
      source: isDisplayTask(task) ? sourceOf(task, stmt.range) : undefined,
      modName: fiber.modName,
    }
  }

  /**
   * One task's share of a cancel, then each task it spawned. The whole subtree
   * is stopped together: a spawned task runs on its parent's channels, so one
   * left behind goes on reporting into a run the student has stopped (#578).
   */
  private cancelOne(id: SchedulerId): void {
    // A step-mode task may be parked in a gate (not in `tasks`), running a burst
    // (in both), suspended on an async action (in `suspensions`, possibly with a
    // gate as well), or a plain task may be in `tasks` only. Handle all cases.
    const gate = this.steppingGates.get(id)
    const susp = this.suspensions.get(id)
    const taskI = this.tasks.findIndex((t) => t.id === id)
    if (gate === undefined && susp === undefined && taskI === -1) {
      return
    }
    // Read before the recursion, which empties the very collections it searches.
    const children = this.childrenOf(id)
    if (taskI !== -1) {
      this.tasks.splice(taskI, 1)
    }
    if (gate) {
      this.steppingGates.delete(id)
      gate.resolve() // unblock any pending stepStmt/stepAll awaiter
    }
    this.suspensions.delete(id)
    this.tracesStarted.delete(id)
    this.nextCaption.delete(id)
    children.forEach((childId) => {
      this.cancelOne(childId)
    })
  }

  /**
   * The ids of the tasks `id` spawned, wherever they now sit: on the run queue,
   * suspended on an action of their own, or parked in a gate.
   *
   * Read off the tasks themselves rather than out of a registry kept alongside
   * them, so a task that ends -- by any of the several routes it can -- leaves
   * nothing behind to go stale (#515).
   */
  private childrenOf(id: SchedulerId): SchedulerId[] {
    const living = [
      ...this.tasks,
      ...this.suspensions.values(),
      ...[...this.steppingGates.values()].map((g) => g.task),
    ]
    // Deduped: one task can sit in two of those at once.
    return [...new Set(living.filter((t) => t.parent === id).map((t) => t.id))]
  }

  pauseExecution() {
    this.currentLoop = null
  }

  resumeExecution() {
    if (this.currentLoop !== null) {
      return
    }
    const loop = Symbol('execute loop')
    this.currentLoop = loop
    void this.execute(loop)
  }

  stepTask(task: SchedulerTask): StepResult | undefined {
    const { fiber } = task
    if (fiber.isDone()) {
      throw new ICE(
        'Scheduler.execute',
        'Scheduling invariant violated: a completed fiber remains in the task queue!',
      )
    }

    try {
      return fiber.step()
    } catch (e) {
      if (e instanceof FiberSignal) {
        // Defensive: applyFn handles this signal and never rethrows it, so
        // arriving here means a primitive threw one outside a call.
        throw new ICE(
          'Scheduler.stepTask',
          'A fiber signal escaped applyFn!',
        )
      }
      if (e instanceof SuspendSignal) {
        // A blocking primitive suspended the fiber; hand the async action to
        // processStepResult, which runs it and resumes the fiber with the
        // result. The signal's range is the call that suspended (see applyFn),
        // carried along so a rejection can be reported there.
        return blockOnStep(e.action, e.range, e.modName, e.call)
      }
      if (!(e instanceof ScamperError)) {
        // either the runtime broke and threw an ICE (which is bad)
        // or we have an unexpected error somewhere (which is really bad)
        // either way, we should probably just rethrow this...
        throw e
      }
      // Give an installed with-handler a chance to recover. ReportError (the
      // query/inspection mechanism) is deliberately never caught by a user
      // handler; ICEs are already excluded above.
      if (!(e instanceof ReportError) && fiber.handleError(e)) {
        return undefined
      }
      if (fiber.currentFrame) noteCalls(e, fiber.currentFrame)
      if (isReportTask(task)) {
        console.debug(e)
        task.err.report(e)
        this.endCurrFiber(task)
        return undefined
      }
      this.reportAndUnwind(e, task)
      return undefined
    }
  }

  /**
   * Handles a step's suspension, output and step gate. Reached only for a step
   * `needsProcessing` says has work here; `runBurst` settles the rest (#791).
   *
   * @returns true when this step took over managing the task's place in the run
   * queue -- it has already dequeued the task and will re-schedule it (or signal
   * its completion) itself, asynchronously. The caller must then NOT also
   * advance/remove it: the task's place is no longer this iteration's to
   * settle. Locating tasks by identity makes a stray call a no-op today, where
   * it used to remove the wrong task or trip the empty-queue check (#315,
   * #515) -- but the rule is what keeps it one.
   *
   * N.B., stepTask's isReportTask error branch also dequeues (via endCurrFiber)
   * and then yields `undefined` here, which reports false -- the one place that
   * does not follow this rule. It is harmless because moveNextTask locates the
   * task by identity: finding it already gone, it neither removes a second one
   * nor moves the cursor.
   */
  processStepResult(
    stepResult: StepResult | undefined,
    task: SchedulerTask,
  ): boolean {
    const fiber = task.fiber
    if (!stepResult) {
      return false
    }
    if (stepResult.tag === 'block-on') {
      // A blocking primitive suspended the fiber mid-expression. Pull the task
      // out of the run queue, run the async action, and on completion resume the
      // SAME fiber in place -- pushing the resolved value as the primitive's
      // result (no advanceStmt: we're mid expression, not at a statement
      // boundary).
      this.suspendTask(task)
      stepResult.action().then(
        (value) => {
          // A reduction is emitted here, so a cancel has to be honoured here
          // rather than at resumeOrComplete, exactly as in the rejection
          // branch below: otherwise a stopped run gains a trailing trace line
          // (#577).
          if (!this.isSuspended(task)) {
            return
          }
          // The suspended call becoming its value is a reduction -- whether or
          // not it completes a frame (#758, #734) -- and it happens here rather
          // than in the per-op loop, so this is where a trace must render it.
          //
          // Deliberately not parked afterwards in step mode: the task is
          // already out of the run queue, so parking would dequeue it twice
          // and strand the suspension. One click therefore advances the trace
          // two reductions at a blocking call.
          const resumeResult = fiber.resumeWithValue(value)
          if (resumeResult !== minorStep && isDisplayTask(task)) {
            this.emitReduction(task)
          }
          // Through resumeOrComplete, not schedule: that is where the
          // suspension is cleared and a cancel that landed mid-action is
          // honoured. Equivalent to scheduling directly, since resumeWithValue
          // never advances the statement index, so the fiber cannot be done.
          this.resumeOrComplete(task)
        },
        (err: unknown) => {
          // Reported at the call site, so a cancel has to be honoured here
          // rather than at resumeOrComplete: by then the error is already in
          // the stopped run's output (#577).
          if (!this.isSuspended(task)) {
            return
          }
          // A rejected async action surfaces as a runtime error at the blocking
          // call, catchable by an enclosing with-handler (via handleError).
          const scamperErr =
            err instanceof ScamperError
              ? err
              : new ScamperError(
                  'Runtime',
                  err instanceof Error ? err.message : String(err),
                )
          // The error was raised inside the action, far from the call that
          // suspended the fiber, so it arrives unlocated. Point it at that call
          // -- the range the step carries -- unless it named a site itself
          // (#342). Done before handleError so a with-handler sees it too.
          scamperErr.range ??= stepResult.range
          scamperErr.modName ??= stepResult.modName
          if (!fiber.handleError(scamperErr)) {
            if (fiber.currentFrame) {
              noteCalls(scamperErr, fiber.currentFrame, stepResult.call)
            }
            task.err.report(scamperErr)
            fiber.advanceStmt()
          }
          this.resumeOrComplete(task)
        },
      ).catch((e: unknown) => {
        // Both callbacks run detached, outside the try/catch `runBurst` wraps
        // every step in, so a throw from either -- a renderer or the tracer
        // raising on the emit above, an ICE out of handleError -- would settle
        // nothing at all: the run's owner waits on `onComplete` forever and
        // the IDE's Run button never comes back. Catches only what the
        // callbacks themselves throw; the action's own rejection is the
        // branch above.
        this.failTask(task, e)
      })
      // Handled asynchronously; don't fall through to the display-task branch
      // (which would re-process this suspended fiber as a reduction and re-park,
      // double-removing it from the queue).
      return true
    }

    if (!isDisplayTask(task)) {
      return false
    }

    const { out } = task
    const gate = task.stepping ? this.steppingGates.get(task.id) : undefined
    const isMinor =
      stepResult.tag === 'minor' || stepResult.tag === 'yield'

    // Emit this step's output, tracking whether it produced a user-visible
    // reduction. Two kinds of step end a statement with a value: a `display`,
    // which renders as the final reduction step (`--> value`) in a traced run
    // and raw otherwise, and a `define`, whose value is likewise the trace's
    // last step but is never printed on its own (#568).
    const endsStatement =
      stepResult.tag === 'display' ||
      (stepResult.tag === 'trace' && stepResult.stmtValue === true)
    let emittedVisible = false
    if (endsStatement && task.isTracing && task.stepper) {
      // The statement handler advanced the fiber before returning, so the
      // statement that produced this value is the one just behind the index.
      const v = task.stepper.final(fiber.lastResult, fiber.topLevelEnv)
      if (v !== undefined) {
        this.captionUpTo(task, fiber.stmtIndex - 1)
        out.send(this.mkTraceValue(task, v))
        emittedVisible = true
      }
    } else if (stepResult.tag === 'display') {
      this.captionUpTo(task, fiber.stmtIndex - 1)
      // Its renderers belong to this task's run, whenever they are used.
      this.steppingTask = task
      const program = programRenderers(fiber)
      this.steppingTask = undefined
      out.send(fiber.lastResult, program)
    } else if (!isMinor) {
      // A trace (major) step: render the reduction, if it is user-visible.
      emittedVisible = this.emitReduction(task)
    }

    // Step-mode pause: 'step' pauses after each user-visible reduction;
    // 'statement' after each completed statement (the index advances -- checked
    // here so we pause *after* the statement's value is emitted, not on the
    // interior step that merely empties the frame stack); 'all' never pauses. A
    // finished fiber is never parked (it completes via moveNextTask instead).
    if (gate) {
      const advanced = fiber.stmtIndex > gate.lastStmtIdx
      gate.lastStmtIdx = fiber.stmtIndex
      const park =
        !fiber.isDone() &&
        (gate.mode === 'step'
          ? emittedVisible
          : gate.mode === 'statement'
            ? advanced
            : false)
      if (park) {
        // parkInGate dequeued the task, so the caller must leave currTaskIdx
        // alone -- removeTaskFromQueue swapped a different task into this slot,
        // and advancing past it would skip that task for a round.
        this.parkInGate(task)
        return true
      }
    }

    // No advance here: the caller advances for every step that reaches this
    // return, and doing it again moved the cursor two places on a minor step --
    // which is almost every step -- so the task behind this one was never
    // reached at all (#415).
    return false
  }

  /**
   * Emits the mid-statement reduction a major step produced, if the run is
   * being traced and the step is user-visible. Shared by the two places a
   * reduction can arise -- the per-step path and a blocking primitive's resume
   * (#758) -- so the two cannot drift.
   *
   * @returns whether a reduction was emitted.
   */
  private emitReduction(task: DisplayTask): boolean {
    if (!task.isTracing || !task.stepper) return false
    const v = task.stepper.render(task.fiber)
    if (v === undefined) return false
    // Mid-statement, so the index still points at the statement running.
    this.captionUpTo(task, task.fiber.stmtIndex)
    task.out.send(this.mkTraceValue(task, v))
    return true
  }

  /**
   * Wraps a traced run's reduction for output. The run's *first* emitted value
   * renders bare and every later one carries the `-->` reduction marker, which
   * reads as "reduced from the line above".
   *
   * N.B. this is per-*run*, not per-statement: a fresh fiber has no frames to
   * raise, so the opening line can only be the first thing actually emitted --
   * for `(define x 5)` that is the defined value, not the source text. Later
   * statements therefore have their opening state marked `-->` even though
   * nothing reduced to it. Longstanding CLI behavior, preserved deliberately;
   * per-statement tracking would change the pinned `--trace` output.
   */
  private mkTraceValue(task: DisplayTask, v: Value): Value {
    if (this.tracesStarted.has(task.id)) {
      return mkTraceOutput(v)
    }
    this.tracesStarted.add(task.id)
    return mkTraceStart(v)
  }

  /**
   * Captions every statement through `stmtIdx` that has not been captioned
   * yet, in program order.
   *
   * Statements that produce no output -- an import, a define -- are captioned
   * too, each in its own caption rather than lumped in with the next one that
   * does print. They are emitted here, on the way past, because that is where
   * they belong in the output: after whatever the previous statement printed
   * and before whatever the next one does.
   *
   * One caption per *source form*, not per statement: expansion turns
   * `(struct point (x y))` into a define per field and `(define-export x e)`
   * into a define and an export, all carrying the range of the form they came
   * from. Captioning each of them repeated one line of the student's code
   * three or four times over.
   *
   * @param stmtIdx the last statement to caption. Which one that is depends on
   *        where the caller sits: a completed statement has already advanced
   *        the fiber past itself, while a mid-statement reduction has not.
   */
  private captionUpTo(task: DisplayTask, stmtIdx: number): void {
    const beginStatement = task.out.beginStatement
    if (task.src === undefined || beginStatement === undefined) return

    let next = this.nextCaption.get(task.id) ?? 0
    // Where the last caption was cut from, so the statements one source form
    // expanded into share it. Seeded from the statement before this batch,
    // because a form's statements can straddle two calls: output arriving
    // part-way through one caption up to there and no further. Guarded on
    // `next > 0` -- `statementAt(-1)` is the *last* statement of the program,
    // which for a one-statement program would suppress its only caption.
    let captioned =
      next > 0 ? task.fiber.statementAt(next - 1)?.range : undefined
    for (; next <= stmtIdx; next++) {
      const stmt = task.fiber.statementAt(next)
      if (stmt === undefined) break
      const text = sourceOf(task, stmt.range)
      if (text === undefined) continue
      // Same range as the caption before it: the same piece of source, which
      // the student wrote once and should see once.
      if (captioned !== undefined && rangesEqual(captioned, stmt.range)) continue
      if (text.length > 0) {
        beginStatement.call(task.out, text, next)
        captioned = stmt.range
      }
    }
    this.nextCaption.set(task.id, next)
  }

  /**
   * Captions whatever is left once a task has run to the end -- the trailing
   * statements that printed nothing, which no output ever came along to caption
   * on the way past.
   */
  private captionRemaining(task: SchedulerTask): void {
    if (isDisplayTask(task) && task.fiber.isDone()) {
      this.captionUpTo(task, task.fiber.statementCount - 1)
    }
  }

  /**
   * Pulls `task` out of the run queue and records that it is waiting on an async
   * action. The record is what lets cancelTask find a task that is in neither
   * the queue nor a gate, and the action's settle path (resumeOrComplete)
   * consumes it.
   */
  private suspendTask(task: SchedulerTask): void {
    if (!this.removeTaskFromQueue(task)) {
      // Not the queue's any more, so not this step's to suspend: a cancel took
      // it during the step, and an entry here would undo that (#578).
      return
    }
    this.suspensions.set(task.id, task)
  }

  /**
   * Whether `task` is still waiting for its async action. If not, it was stopped
   * (or died) meanwhile, and the action must give up at once, reporting nothing
   * and resuming nothing (#577).
   *
   * Asks after the task itself, not its id: the entries of a REPL share one, so
   * the next entry may be waiting under it already.
   */
  private isSuspended(task: SchedulerTask): boolean {
    return this.suspensions.get(task.id) === task
  }

  /**
   * Pulls the current (stepping) task out of the run queue and parks it in its
   * gate, awaiting a step()/resume(). The step-mode counterpart of
   * `suspendTask`: dequeue and return, never touching currTaskIdx. Wakes any
   * pending resume() awaiter.
   */
  private parkInGate(task: DisplayTask): void {
    this.removeTaskFromQueue(task)
    const gate = this.steppingGates.get(task.id)
    if (gate) {
      gate.parked = true
      const resolve = gate.resolve
      gate.resolve = () => {
        /* this awaiter has been settled */
      }
      resolve()
    }
  }

  /** Re-schedules a parked task (reviving the idle loop, exactly as block-on's
   * `this.enqueue(task)` does). No-op unless the task is genuinely parked. */
  private wakeGate(id: SchedulerId): void {
    const gate = this.steppingGates.get(id)
    // Only wake a *parked* task. A running task, or one suspended mid-block-on
    // (removed from the queue but not parked), must not be re-scheduled -- doing
    // so would run the fiber twice / double-queue it.
    if (!gate?.parked) {
      return
    }
    if (gate.task.fiber.isDone()) {
      this.steppingGates.delete(id)
      this.tracesStarted.delete(id)
      this.nextCaption.delete(id)
      const resolve = gate.resolve
      gate.task.onComplete?.()
      resolve()
      return
    }
    gate.parked = false
    this.enqueue(gate.task)
  }

  /** Advance a parked step-mode run by one user-visible reduction, then re-park. */
  step(id: SchedulerId): void {
    const gate = this.steppingGates.get(id)
    if (!gate) {
      return
    }
    gate.mode = 'step'
    this.wakeGate(id)
  }

  /**
   * Resume a parked step-mode run under a pause policy. The returned promise
   * resolves when the run next parks (statement boundary), completes, or is
   * aborted (pauseStepping/cancel).
   */
  resume(id: SchedulerId, mode: StepMode): Promise<void> {
    const gate = this.steppingGates.get(id)
    if (!gate) {
      return Promise.resolve()
    }
    // Settle any previously-pending resume awaiter before taking over its slot,
    // so its promise can't be lost (which would hang it forever).
    const prev = gate.resolve
    gate.resolve = () => {
      /* this awaiter has been settled */
    }
    prev()
    return new Promise<void>((resolve) => {
      gate.mode = mode
      gate.resolve = resolve
      this.wakeGate(id)
    })
  }

  /** Downgrade a running statement/all burst back to single-step, so it re-parks
   * at the next user-visible reduction (keeps the stepping session alive). */
  pauseStepping(id: SchedulerId): void {
    const gate = this.steppingGates.get(id)
    if (gate) {
      gate.mode = 'step'
    }
  }

  private async execute(loop: symbol): Promise<void> {
    while (this.currentLoop === loop) {
      if (this.tasks.length === 0) {
        this.retire(loop)
        return
      }
      // Yield before stepping so callers can observe scheduled tasks (e.g. UI
      // run-in-progress) before fibers run in this frame.
      await schedulerYield()
      const startTime = performance.now()
      // A quantum alternates synchronous bursts with the one step that ended
      // each, which is the only place this loop awaits within a quantum. So
      // every step that can `send` is still followed by a microtask boundary,
      // which #515's deferred cancel relies on.
      for (;;) {
        const pending = this.runBurst(loop, startTime)
        if (pending === undefined) {
          break
        }
        const { task, stepResult } = pending
        try {
          // A step that suspended the fiber or parked it has already taken the
          // task out of the run queue and owns re-scheduling it; settling its
          // place here as well is not this iteration's to do. Since #515 a stray call is a no-op rather than
          // a corruption -- it used to remove a second task, or trip the
          // empty-queue check (#315).
          const taken = this.processStepResult(stepResult, task)
          // A cancel that the step asked for lands here (#515).
          await Promise.resolve()
          if (!taken) {
            this.moveNextTask(task)
          }
        } catch (e) {
          this.failInLoop(loop, task, e)
        }
      }
    }
  }

  /**
   * Steps the queued tasks round-robin, one step each in turn, until a step
   * has work for `processStepResult`, the quantum is spent, the loop is
   * retired, or the queue is empty. Synchronous, so the steps with nothing to
   * process -- almost all of them -- pay no `await` (#791).
   *
   * @returns the step to process and the task that took it, or undefined if
   *          the burst ended for any other reason.
   */
  private runBurst(loop: symbol, startTime: number): PendingStep | undefined {
    // The quantum is consulted every OPS_PER_CLOCK_CHECK steps, not on every
    // one: a step is a single LPM op, so reading the clock per iteration
    // cost a compute-bound program ~7% of its runtime (#730).
    //
    // Only *minor* steps are batched. Any other step can apply a native of
    // any cost -- `scene->pixels` on a photo, say -- so a batch spanning
    // those would overshoot the quantum by 256 times whatever the dearest one
    // took, not by the tens of microseconds 256 LPM ops cost. Each one
    // therefore resets the count below, which keeps the old per-step bound
    // exactly where cost is unbounded. A step that ends the burst resets it
    // too, since the next burst starts at 0.
    let opsUntilClockCheck = 0
    for (;;) {
      if (opsUntilClockCheck === 0) {
        if (performance.now() - startTime >= this.timeQuantum) {
          return undefined
        }
        opsUntilClockCheck = OPS_PER_CLOCK_CHECK
      }
      opsUntilClockCheck--
      if (this.currentLoop !== loop) {
        return undefined
      }
      if (this.currTaskIdx >= this.tasks.length) {
        // check if there are any left; if there are none, wait for more
        if (this.tasks.length === 0) {
          return undefined
        }
        // otherwise go back to the beginning
        this.currTaskIdx = 0
      }
      // In range: the check above saw to it.
      const task = this.tasks[this.currTaskIdx]
      try {
        this.steppingTask = task
        let stepResult: StepResult | undefined
        try {
          stepResult = this.stepTask(task)
        } finally {
          // Only across the step itself: what runs between steps -- a
          // microtask one queued, `processStepResult` -- belongs to no task.
          this.steppingTask = undefined
        }
        if (needsProcessing(stepResult, task)) {
          return { task, stepResult }
        }
        // A frame-completing step's own op was bookkeeping (#737), so it is
        // as cheap as a minor one.
        if (stepResult !== minorStep && stepResult !== frameCompletedStep) {
          opsUntilClockCheck = 0
        }
        this.moveNextTask(task)
      } catch (e) {
        this.failInLoop(loop, task, e)
      }
    }
  }

  /**
   * A fatal error inside the loop: an ICE or a genuine runtime bug, since
   * stepTask rethrows anything that is not a ScamperError. Handled as
   * `failTask` handles one -- the task is poisoned, so it is dropped rather
   * than left to kill the next round too -- but with `loop` retired first if
   * the error is to escape, or resumeExecution() would see a "running" loop
   * that has in fact died and return early forever, wedging this scheduler
   * (and, for the Scamper singleton, every later run) with nothing surfaced.
   */
  private failInLoop(loop: symbol, task: SchedulerTask, e: unknown): void {
    if (task.onFatal === undefined) {
      this.retire(loop)
    }
    this.failTask(task, e)
  }

  /**
   * Forgets `task` entirely: out of the run queue (wherever it sits) and out of
   * every id-keyed record of it. Unlike removeTaskFromQueue this is
   * positional-agnostic and tolerates an already-dequeued task, since a fatal
   * error can strike either side of a dequeue.
   */
  private dropTask(task: SchedulerTask): void {
    const i = this.tasks.findIndex((t) => t.id === task.id)
    if (i !== -1) {
      this.tasks.splice(i, 1)
    }
    // Resolve the gate as cancelTask/endCurrFiber do: a step-mode run killed
    // mid-burst still has a resume() awaiter, and the IDE's step buttons stay
    // disabled until it settles.
    const gate = this.steppingGates.get(task.id)
    if (gate) {
      this.steppingGates.delete(task.id)
      gate.resolve()
    }
    this.suspensions.delete(task.id)
    this.tracesStarted.delete(task.id)
    this.nextCaption.delete(task.id)
  }

  /**
   * A fatal error: forget the poisoned task, then hand the error to its owner.
   * With no `onFatal` to hand it to, it escapes as an unhandled rejection --
   * which is what an uncaught throw in a detached callback does today, so
   * nothing is hidden that was not hidden before. Inside the `execute` loop,
   * use `failInLoop`, which also retires the loop.
   */
  private failTask(task: SchedulerTask, e: unknown): void {
    this.dropTask(task)
    if (task.onFatal === undefined) {
      throw e
    }
    task.onFatal(e)
  }

  /**
   * Takes `task` out of the run queue, wherever it now sits, by moving the last
   * one into its slot rather than shifting everything down. `currTaskIdx` is
   * left alone: it now names whatever was moved, which has yet to run.
   *
   * Located by identity rather than by `currTaskIdx`, because that index goes
   * stale. `execute` awaits between stepping a task and settling its place, and a
   * `cancelTask` landing in that window splices the queue out from under the
   * index -- so removing by it removed, and completed, whichever task had
   * shifted into the slot (#515). Which is #415's failure
   * again: a run signalling someone else's completion and never its own.
   *
   * @returns whether `task` was still queued. False when something else already
   *          dequeued it -- a cancellation being the ordinary cause -- and the
   *          caller must then leave the queue alone rather than remove a task
   *          on its behalf.
   */
  private removeTaskFromQueue(task: SchedulerTask): boolean {
    const index = this.tasks.findIndex((t) => t.id === task.id)
    if (index === -1) {
      return false
    }
    // In range, so there is a last task to move -- itself, if it is the last.
    this.tasks[index] = this.tasks[this.tasks.length - 1]
    this.tasks.pop()
    return true
  }

  private endCurrFiber(task: SchedulerTask) {
    if (!this.removeTaskFromQueue(task)) {
      // Already gone: cancelled out from under this iteration. `cancelTask` has
      // settled its gate, and whoever called that knows that the run is over.
      return
    }
    // A completed step-mode run: drop its gate and wake any pending
    // stepStmt/stepAll awaiter, then signal completion.
    this.captionRemaining(task)
    this.tracesStarted.delete(task.id)
    this.nextCaption.delete(task.id)
    const gate = this.steppingGates.get(task.id)
    if (gate) {
      this.steppingGates.delete(task.id)
      gate.resolve()
    }
    task.onComplete?.()
  }

  /**
   * Puts a suspended task on the run queue, now that its imports have loaded or
   * its blocking primitive has settled, or signals its completion if that
   * failed and its statement was the program's last.
   *
   * N.B., the isDone check is the point: `enqueue` rejects a finished fiber, so
   * re-scheduling one raises an ICE from inside a detached promise, killing the
   * run silently (#341). The task is already out of the queue at this point, so
   * completion is signaled directly rather than through endCurrFiber.
   *
   * A task that was stopped meanwhile is left alone (#534).
   */
  private resumeOrComplete(task: SchedulerTask) {
    if (!this.isSuspended(task)) return
    this.suspensions.delete(task.id)
    if (task.fiber.isDone()) {
      this.captionRemaining(task)
      this.tracesStarted.delete(task.id)
      this.nextCaption.delete(task.id)
      task.onComplete?.()
    } else {
      this.enqueue(task)
    }
  }

  private moveNextTask(task: SchedulerTask) {
    if (!task.fiber.isDone()) {
      // Advance past where this task sits *now*, not past the slot it sat in
      // when the step began: a `cancelTask` during the step shifts the queue
      // beneath it (#515). Gone from the queue entirely, the cursor stays put
      // -- whatever moved into that slot has not had its turn.
      const index = this.tasks.findIndex((t) => t.id === task.id)
      if (index !== -1) {
        this.currTaskIdx = index + 1
      }
      return
    }
    this.endCurrFiber(task)
  }

  private reportAndUnwind(e: ScamperError, task: DisplayTask) {
    // An error is output too, and which statement raised it is the first thing
    // worth knowing. The fiber has not advanced past the failing statement yet.
    this.captionUpTo(task, task.fiber.stmtIndex)
    task.err.report(e)
    task.fiber.advanceStmt()
  }

  /**
   * Ends `loop`, but only if it is still the live one: a loop already retired
   * by a pause must not clear the liveness of the loop that replaced it.
   */
  private retire(loop: symbol): void {
    if (this.currentLoop === loop) {
      this.currentLoop = null
    }
  }

  /** @returns whether the scheduler is stopped, i.e. no loop is live. */
  private wasPaused(): boolean {
    return this.currentLoop === null
  }

  async setTimeQuantumFromFPS(): Promise<void> {
    const timeQuantum = await new Promise<number>((resolve) => {
      let numFrames = 0
      const startTime = performance.now()

      function checkRate() {
        numFrames++
        const duration = performance.now() - startTime

        if (duration >= 1000) {
          const fps = Math.floor((numFrames * 1000) / duration)
          resolve(1000 / fps)
          return
        }

        requestAnimationFrame(checkRate)
      }

      requestAnimationFrame(checkRate)
    })
    this.timeQuantum = timeQuantum
  }
}

/**
 * Whether `processStepResult` has work to do for a step, which decides whether
 * `execute` awaits it (#791). Most steps have none: a minor one on any run,
 * and a call, `if`, `let` or statement end on a run nobody is tracing.
 *
 * What it has work for is a step that suspends the fiber, one that can `send`,
 * an error (already reported, so output too), and every step of a task being
 * single-stepped, whose gate sees each one. The switch is exhaustive, so a new
 * kind of step cannot skip it without a decision here, and is ordered by how
 * often each kind occurs, since it runs on every step.
 */
function needsProcessing(
  result: StepResult | undefined,
  task: SchedulerTask,
): boolean {
  switch (result?.tag) {
    case 'minor':
    case 'yield':
      return isStepping(task)
    case 'trace':
      return isStepping(task) || (isDisplayTask(task) && task.isTracing)
    case 'display':
      return isDisplayTask(task)
    case 'block-on':
    case undefined:
      return true
  }
}

function isStepping(t: SchedulerTask): boolean {
  return isDisplayTask(t) && t.stepping === true
}

function isDisplayTask(t: SchedulerTask): t is DisplayTask {
  return typeof t === 'object' && 'out' in t && 'isTracing' in t
}

/**
 * @returns what `range` spans in the source of `task`. Undefined if it is not in
 *          there: macro expansion can leave a statement pointing into a library
 *          (see the contract-error ranges), which would be a slice of the wrong file.
 */
function sourceOf({ src }: DisplayTask, { begin, end }: Range): string | undefined {
  if (src === undefined || begin.idx < 0 || end.idx < begin.idx || end.idx >= src.length) {
    return undefined
  }
  return src.slice(begin.idx, end.idx + 1).trim()
}

function isReportTask(t: SchedulerTask): t is QueryTask {
  return !isDisplayTask(t)
}
