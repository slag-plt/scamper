import { ErrorChannel, FiberSignal, ICE, OutputChannel, rangesEqual, ReportError, ScamperError, SuspendSignal, Value } from '.'
import { noteCalls } from './calls'
import {
  blockOnStep,
  Fiber,
  frameCompletedStep,
  minorStep,
  StepResult,
} from './fiber'
import { programRenderers } from './program-renderers.js'
import { FiberTraceStepper } from './raiser.js'
import { schedulerYield } from './scheduler-yield.js'
import { mkTraceOutput, mkTraceStart } from './trace/index.js'
import * as S from '../scheme'
import { diagnosticToError } from '../scheme/diagnostic'

const DEFAULT_REFRESH_RATE = 60

///// Scheduler Tasks //////////////////////////////////////////////////////////

export type SchedulerId = string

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
  // The fiber of the file whose code this is, for a file being imported or a
  // callback made by one. Such a callback looks names up there, rather than at
  // the top level of the program.
  file?: Fiber
  fiber: Fiber
  err: ErrorChannel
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

// A task suspended on an async action -- a blocking primitive's promise, or a
// file import's load -- keyed by SchedulerId in `suspensions`. Like a parked
// task it is NOT in the run queue; unlike one it may *also* have a gate, since a
// step-mode run can suspend mid-burst. `cancelled` is set by cancelTask and read
// by the action's settle path, which is the only place that can act on it: the
// action is still pending when the cancel lands.
interface Suspension {
  task: SchedulerTask
  cancelled: boolean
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
  // Tasks suspended on an async action, keyed by id. A suspended task lives
  // here, not in `tasks` -- so this is where cancelTask finds one.
  private suspensions = new Map<SchedulerId, Suspension>()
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

  schedule(task: SchedulerTask): void {
    if (task.fiber.isDone()) {
      throw new ICE(
        'Scheduler.schedule',
        'Scheduling invariant violated: scheduling completed fibers is disallowed!',
      )
    }
    if (isDisplayTask(task) && task.isTracing) {
      task.fiber.unfold = task.stepper?.unfold
    }
    // Seed the step gate on the initial schedule of a step-mode run (not on the
    // re-schedules that wakeGate performs, which must preserve mode/dedup state).
    if (isDisplayTask(task) && task.stepping && !this.steppingGates.has(task.id)) {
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
    this.tasks.push(task)
    this.resumeExecution()
  }

  /**
   * Stops the run `id` names, along with every task it spawned -- an import's
   * module fiber, and whatever that module imported in turn.
   */
  cancelTask(id: SchedulerId): void {
    // A suspension already marked cancelled is the whole story: the task is out
    // of the queue and out of its gate, and the entry is still here only
    // because the action it waits on has yet to settle. So a second stop has
    // nothing left to do -- as it has for a queued task, which the first one
    // dequeued. Its children went with it, and a cancelled task spawns no more.
    if (this.suspensions.get(id)?.cancelled) {
      return
    }
    const wasPaused = this.wasPaused()
    this.pauseExecution()
    this.cancelOne(id, true)
    if (!wasPaused) {
      this.resumeExecution()
    }
  }

  /**
   * One task's share of a cancel, then each task it spawned. The whole subtree
   * is stopped together: a spawned task runs on its parent's channels, so one
   * left behind goes on reporting into a run the student has stopped (#578).
   *
   * @param report whether to tell the task's owner. True for the run the stop
   *        named and false for everything below it, which shares that run's
   *        error channel and would otherwise say "cancelled" once per task.
   */
  private cancelOne(id: SchedulerId, report: boolean): void {
    // A step-mode task may be parked in a gate (not in `tasks`), running a burst
    // (in both), suspended on an async action (in `suspensions`, possibly with a
    // gate as well), or a plain task may be in `tasks` only. Handle all cases.
    const gate = this.steppingGates.get(id)
    const susp = this.suspensions.get(id)
    const taskI = this.tasks.findIndex((t) => t.id === id)
    if (gate === undefined && susp === undefined && taskI === -1) {
      return
    }
    if (report) {
      // Every lookup names the same task object, so the order says only which
      // place happened to hold it.
      const errCh = gate?.task.err ?? susp?.task.err ?? this.tasks[taskI].err
      errCh.report(new ScamperError('Runtime', 'Evaluation cancelled'))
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
    if (susp) {
      if (children.length === 0) {
        // Flagged rather than deleted: the action is still pending, and the
        // flag is what its settle path reads to leave the task off the queue.
        // Set alongside the gate branch above, not instead of it -- a step-mode
        // run is both.
        susp.cancelled = true
      } else {
        // Waiting on a module it spawned, not on an action of its own -- the
        // load that produced that module has already settled, so nothing is
        // left to read a flag. That module is cancelled just below and will
        // never complete, so this is the entry's last chance to be consumed;
        // left behind it would outlive the run, holding the task's fiber and
        // channels for the life of the page.
        this.suspensions.delete(id)
      }
    }
    this.tracesStarted.delete(id)
    this.nextCaption.delete(id)
    children.forEach((childId) => {
      this.cancelOne(childId, false)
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
      ...[...this.suspensions.values()].map((s) => s.task),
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
  async processStepResult(
    stepResult: StepResult | undefined,
    task: SchedulerTask,
  ): Promise<boolean> {
    const fiber = task.fiber
    if (!stepResult) {
      return false
    }
    if (stepResult.tag === 'import-file') {
      // Resolved lazily, never at module load: src/fs reaches OPFS, and this
      // module is pulled in during test setup -- an eager import would capture
      // the real file system before a test could mock it. Same reason
      // src/scheme/scope.ts and src/js/file do it this way.
      const { getFS } = await import('../fs')
      // The existence probe can fail outright -- the FS singleton may be
      // uninitialized, or the host may refuse the name (one that reaches
      // outside the working directory, say -- see #340). Report that to the
      // task's error channel: letting it escape execute() would kill the
      // scheduler loop and silently stop stepping every other running task.
      let exists: boolean
      try {
        exists = await getFS().fileExists(stepResult.filename)
      } catch (e) {
        // A probe that fails after the stop is not news: the student was
        // already told the run was cancelled (#577).
        if (this.cancelledMidStep(task)) {
          return true
        }
        task.err.report(
          e instanceof ScamperError
            ? e
            : new ScamperError(
                'Runtime',
                `Attempted to import file "${stepResult.filename}" but it could not be read!`,
              ),
        )
        this.endCurrFiber(task)
        return true
      }
      // The same window, the probe having answered rather than failed. Neither
      // branch below may act on a task the stop has already taken: reporting
      // would talk into a stopped run, and *suspending* would erase the stop
      // outright -- the fresh entry reads `cancelled: false`, so the module
      // loads and runs and the importer is put back on the queue when it ends.
      if (this.cancelledMidStep(task)) {
        return true
      }
      if (!exists) {
        task.err.report(
          new ScamperError(
            'Runtime',
            `Attempted to import file "${stepResult.filename}" but it does not exist!`,
          ),
        )
        this.endCurrFiber(task)
      } else {
        this.suspendTask(task)
        getFS()
          .loadFile(stepResult.filename)
          .then(
            async (_src) => {
              // The load could not be called off, but its results belong to a
              // run that is over: compiling would report the file's
              // diagnostics, and a module fiber would be scheduled onto the
              // cancelled run's channels (#577).
              if (this.abandonIfCancelled(task)) {
                return
              }
              // No second check after this await: `compile` only ever
              // suspends under `scopeCheck`, which the scheduler does not
              // pass, so it resolves synchronously and the continuation is a
              // microtask. A stop click is a macrotask and cannot interleave.
              const { prog, diagnostics } = await S.compile(_src)
              diagnostics.forEach((d) => {
                // The ranges are offsets into the module, not into the program
                // the student is looking at, so each one is reported with the
                // file it belongs to (#557).
                task.err.report(
                  diagnosticToError({ ...d, modName: stepResult.filename }),
                )
              })
              if (prog === undefined) {
                // The diagnostics above are the report; there is no module to
                // bind. Carry on at the next statement, exactly as the
                // failed-to-run and failed-to-load branches below do -- the
                // importer was dequeued before the load, so simply returning
                // would strand it and hang the run.
                fiber.advanceStmt()
                this.resumeOrComplete(task)
                return
              }
              // A module loads with the standard library in scope, exactly as a
              // user program does, so its top-level statements resolve at load
              // time (notably `struct`, which expands to `runtime` calls). The
              // library sits in the env's imports, not its top level, so it is
              // not re-exported by the module (see Env.getTopLevelAsModule).
              // Closures defined in an imported file are stepped over in
              // traces, like the builtin libraries -- but the file is still
              // the student's own code, so its calls keep their contract
              // checks (see CodeOrigin).
              // Named with the file it was read from, so an error raised in
              // it says which file its range is an offset into (#557).
              const moduleFiber = new Fiber(
                prog,
                S.mkInitialEnv(),
                'import',
                stepResult.filename,
              )
              const id = crypto.randomUUID()
              // Binds the module's exports into the importer and resumes it.
              const finishImport = () => {
                // Only the file's declared exports are visible to the importer.
                const mod = moduleFiber.getModule()
                // A qualified file import (alias set) is reachable only as
                // `alias.member`; an unqualified one injects into scope.
                fiber.topLevelEnv =
                  stepResult.alias !== undefined
                    ? fiber.topLevelEnv.extendWithQualifiedImport(
                        stepResult.alias,
                        mod,
                      )
                    : fiber.topLevelEnv.extendWithImport(
                        stepResult.filename,
                        mod,
                      )
                fiber.advanceStmt()
                this.resumeOrComplete(task)
              }
              // An empty (or comment-only) module compiles to zero statements,
              // so its fiber is born done and `schedule` would reject it
              // (#366). Here that throw lands in this detached promise with the
              // importer already dequeued, so the run would hang rather than
              // merely do nothing. There is nothing to run: bind its (empty)
              // exports and carry on.
              if (moduleFiber.isDone()) {
                finishImport()
                return
              }
              this.schedule({
                id,
                // Tied to the importer, so a stop reaches the module as well as
                // the run that asked for it (#578). Registered here rather than
                // when the fiber is built because this is the point past
                // `abandonIfCancelled`: a run stopped before now never gets a
                // module to own.
                parent: task.id,
                run: task.run ?? task.id,
                file: moduleFiber,
                fiber: moduleFiber,
                err: task.err,
                // A fatal error inside the module would otherwise kill the loop
                // with the importer already dequeued, stranding it forever.
                onFatal: (e: unknown) => {
                  task.err.report(
                    new ScamperError(
                      'Runtime',
                      `Attempted to import file "${stepResult.filename}" but it failed to run: ${e instanceof Error ? e.toString() : String(e)}`,
                    ),
                  )
                  fiber.advanceStmt()
                  this.resumeOrComplete(task)
                },
                onComplete: finishImport,
              })
            },
            (_err: unknown) => {
              // A load that fails after the stop is not news: the student was
              // already told the run was cancelled (#577).
              if (this.abandonIfCancelled(task)) {
                return
              }
              task.err.report(
                new ScamperError(
                  'Runtime',
                  `Attempted to import file "${stepResult.filename}" but it failed to load!`,
                ),
              )
              fiber.advanceStmt()
              this.resumeOrComplete(task)
            },
          )
      }
      // This step is fully handled asynchronously; do not fall through to the
      // display-task branch (which would treat it as a reduction and park).
      return true
    }

    if (stepResult.tag === 'block-on') {
      // A blocking primitive suspended the fiber mid-expression. Mirror the
      // import-file pattern: pull the task out of the run queue, run the async
      // action, and on completion resume the SAME fiber in place -- pushing the
      // resolved value as the primitive's result (no advanceStmt: we're mid
      // expression, not at a statement boundary).
      this.suspendTask(task)
      stepResult.action().then(
        (value) => {
          // A reduction is emitted here, so a cancel has to be honoured here
          // rather than at resumeOrComplete, exactly as in the rejection
          // branch below: otherwise a stopped run gains a trailing trace line
          // (#577).
          if (this.abandonIfCancelled(task)) {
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
          if (this.abandonIfCancelled(task)) {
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
    const src = task.src
    const beginStatement = task.out.beginStatement
    if (src === undefined || beginStatement === undefined) return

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
      // Macro expansion can leave a statement pointing into a library rather
      // than into this source (see the contract-error ranges), so a range that
      // does not land inside `src` is skipped rather than shown as a slice of
      // the wrong file.
      const { begin, end } = stmt.range
      if (begin.idx < 0 || end.idx < begin.idx || end.idx >= src.length) continue
      // Same range as the caption before it: the same piece of source, which
      // the student wrote once and should see once.
      if (captioned !== undefined && rangesEqual(captioned, stmt.range)) continue
      const text = src.slice(begin.idx, end.idx + 1).trim()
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
   * action -- an import's load, or a blocking primitive's promise. The record is
   * what lets cancelTask find a task that is in neither the queue nor a gate,
   * and the action's settle path (resumeOrComplete) consumes it.
   *
   * A task that has already left the queue is left alone -- see below.
   */
  private suspendTask(task: SchedulerTask): void {
    if (!this.removeTaskFromQueue(task)) {
      // Not the queue's any more, so not this step's to suspend: a cancel took
      // it while the branch was awaiting. A fresh entry here reads
      // `cancelled: false` and erases that stop, so file none -- and
      // `resumeOrComplete` reads a missing entry as cancelled in its own right
      // (#578), which is what a stopped run wants. The branch guards this case
      // itself, since it must also report nothing; the invariant is kept here
      // as well so no later one can lose a cancel by forgetting to.
      return
    }
    this.suspensions.set(task.id, { task, cancelled: false })
  }

  /**
   * Whether `task` was stopped while this step was awaiting -- in which case
   * the branch must abandon its work at once, reporting nothing, suspending
   * nothing and resuming nothing.
   *
   * A task reaches `processStepResult` from the run queue and stays there until
   * the step settles its place, so finding it gone means a `cancelTask` spliced
   * it out in the meantime and has already told the student the run stopped.
   *
   * The counterpart to `abandonIfCancelled`, which answers the same question
   * for a task that got as far as suspending: there the cancel is a flag on the
   * suspension, here it is the absence of the task from the queue.
   */
  private cancelledMidStep(task: SchedulerTask): boolean {
    return !this.tasks.some((t) => t.id === task.id)
  }

  /**
   * Whether `task`'s run was cancelled while the async action it is suspended
   * on was in flight -- in which case the suspension is consumed here and the
   * caller must abandon the action's work at once, reporting nothing and
   * resuming nothing.
   *
   * The action itself cannot be called off, so its settle path runs regardless;
   * what this buys is stopping it at the *top*, before it reports an import's
   * failure or a rejection into channels belonging to a run the student has
   * already stopped (#577).
   *
   * Distinct from the consume in `resumeOrComplete`, which ends every
   * suspension whatever its outcome: this one takes the entry only when it is
   * cancelled, so a live task keeps its suspension and still settles through
   * that single chokepoint.
   *
   * @returns whether the caller should give up. True means the entry is gone,
   *          which `resumeOrComplete` now reads as "cancelled" in its own
   *          right -- so calling it anyway drops the task rather than putting
   *          it back on the queue.
   */
  private abandonIfCancelled(task: SchedulerTask): boolean {
    if (this.suspensions.get(task.id)?.cancelled !== true) {
      return false
    }
    this.suspensions.delete(task.id)
    return true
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
   * `this.schedule(task)` does). No-op unless the task is genuinely parked. */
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
    this.schedule(gate.task)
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
          // A step that suspended the fiber (block-on, import-file) or parked
          // it has already taken the task out of the run queue and owns
          // re-scheduling it; settling its place here as well is not this
          // iteration's to do. Since #515 a stray call is a no-op rather than
          // a corruption -- it used to remove a second task, or trip the
          // empty-queue check (#315).
          if (!(await this.processStepResult(stepResult, task))) {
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
   * stale. `execute` awaits `processStepResult` between stepping a task and
   * settling its place, and a `cancelTask` landing in that window splices the
   * queue out from under the index -- so removing by it removed, and completed,
   * whichever task had shifted into the slot (#515). Which is #415's failure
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
      // reported to its owner and settled its gate, and completing it here
      // would be a second, contradictory signal.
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
   * Returns a task that an async branch dequeued -- a file import, a blocking
   * primitive -- to the run queue now that its action has settled, or signals
   * its completion if that action's statement was the program's last.
   *
   * N.B., the isDone check is the point: `schedule` rejects a finished fiber, so
   * re-scheduling one raises an ICE from inside a detached promise, killing the
   * run silently (#341). The task is already out of the queue at this point, so
   * completion is signaled directly rather than through endCurrFiber.
   *
   * Also where a cancel that landed during the suspension takes effect: the
   * action was already in flight and could not be called off, so the task is
   * simply not returned to the queue (#534). A settle path that would *report*
   * on the way here gives up sooner, at `abandonIfCancelled` (#577); what is
   * left to drop here is the quiet remainder.
   */
  private resumeOrComplete(task: SchedulerTask) {
    // The suspension is over whatever its outcome, so consume it on every path:
    // an entry left behind would outlive the run -- one per import and per
    // blocking call, each holding its task -- and a cancel arriving afterwards
    // would report against a run that has already finished.
    const susp = this.suspensions.get(task.id)
    this.suspensions.delete(task.id)
    if (susp === undefined || susp.cancelled) {
      // cancelTask has already told the owner, and a cancelled run reached no
      // completion to signal. A missing entry says the same: only a cancel (or
      // a fatal error) takes a task's suspension while it is still suspended,
      // so there is no live run here to put back on the queue either.
      return
    }
    if (task.fiber.isDone()) {
      this.captionRemaining(task)
      this.tracesStarted.delete(task.id)
      this.nextCaption.delete(task.id)
      task.onComplete?.()
    } else {
      this.schedule(task)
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
    case 'import-file':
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

function isReportTask(t: SchedulerTask): t is QueryTask {
  return !isDisplayTask(t)
}
