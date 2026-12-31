import {
  computed,
  inject,
  type InjectionKey,
  provide,
  shallowRef,
  type ShallowRef,
} from 'vue'
import Scamper, { type DisplayRequest } from '../../../scamper'
import type { ScamperError } from '../../../lpm'
import type { StopPlace } from '../../../lpm/scheduler'
import type { Env } from '../../../lpm/lang'
import type { ResultsPaneType } from './use-results-pane'
import { stoppedByAutorun, stoppedByEdit, stoppedByHand } from '../stopped-run'
import type { EditorAccessor } from './editor-context'

export interface ScamperSessionOptions {
  editor: EditorAccessor
  /** @returns the folder that the open file is in. */
  folder: () => string
  /** Called with the source that is being run. */
  onRunScheduled?: (src: string) => void
  /**
   * Called with the source that was run, once a run has finished on its own.
   * A run that was superseded or stopped never reaches this. What checks the
   * file's `@example` lines hangs off it (issue #374).
   *
   * @param env the top level the run left, which the Environment panel draws;
   *        undefined when it, or a file that it imports, did not compile, and so
   *        nothing ran.
   */
  onRunSettled?: (src: string, env?: Env) => void
  /** Called with each error that running `src` puts in the output. */
  onError?: (src: string, e: ScamperError) => void
  /** Called with the text of each value that the program probes. */
  onProbe?: (text: string) => void
  /** Called when the output, errors included, is taken away. */
  onReset?: () => void
  /** Called when someone has stopped a run. */
  onStopped?: () => void
}

/** A run that is going on. */
interface ActiveRun {
  request: DisplayRequest
  /** Whether the output is that of this run: it is not while its imports load. */
  isShown: () => boolean
  /** Makes it so. */
  show: () => void
}

/** What became of code that does not compile. */
export interface CompileFailure {
  /** Whether someone has pressed Run on it, rather than only Autorun. */
  isAsked: boolean
  /** Whether the output is still that of a program that ran before. */
  hasRun: boolean
}

/** @param pane where a run's output goes; null until the pane has mounted. */
function createScamperSession(
  pane: ShallowRef<ResultsPaneType | null>,
  { editor, folder, onRunScheduled, onRunSettled, onError, onProbe, onReset, onStopped }: ScamperSessionOptions,
) {
  const activeRun = shallowRef<ActiveRun | null>(null)
  const scamper = Scamper.getInstance()

  const currentRun = computed(() => activeRun.value?.request.id ?? null)
  const isTracing = computed(() => activeRun.value?.request.tracing ?? false)

  function display() {
    return pane.value?.display
  }

  // How many times the output has been taken away. A callback that was in the
  // middle of running can still fail after that, and its error is not about
  // what the output shows now.
  let resets = 0

  // The newest attempt to run something. An older one can still be compiling, and is
  // dropped then, as is one that was stopped or whose file is no longer open.
  let attempts = 0

  // Whether the output is that of a program, rather than empty for want of one.
  let hasRun = false

  // What to say of a run that was stopped for newer code, if that does not compile and
  // so the output stays as it was then.
  let unsaid: ScamperError | null = null

  /** Set while the code does not compile. The output stays as it was then. */
  const failure = shallowRef<CompileFailure | null>(null)

  /** @param options.keepsPlace whether the output stays scrolled, as the same file runs again */
  function clearOutput(options?: { keepsPlace?: boolean }) {
    resets++
    unsaid = null
    hasRun = false
    failure.value = null
    pane.value?.reset(options)
    onReset?.()
  }

  /** Empties the output, as for another file. */
  function resetOutput() {
    attempts++
    clearOutput()
  }

  /** @returns where the run was, if there is one */
  const cancelRun = (): StopPlace | undefined => {
    attempts++
    const run = activeRun.value
    if (!run) return undefined
    activeRun.value = null
    return scamper.cancel(run.request.id)
  }

  /** Stops the run without a word, as when its file is about to be left. */
  const abandonRun = () => {
    cancelRun()
    pane.value?.settle()
  }

  /** Stops the run, if there is one, and has the output say so. */
  const stopRunSaying = (say: (place: StopPlace | undefined) => ScamperError) => {
    const run = activeRun.value
    run?.show()
    const place = cancelRun()
    if (run !== null) display()?.report(say(place))
    pane.value?.settle()
  }

  /** Stops the run as someone has asked for. */
  const stopRun = () => {
    if (activeRun.value !== null) onStopped?.()
    stopRunSaying(stoppedByHand)
  }

  /** Stops the run as it took longer than Autorun gives it. */
  const timeOutRun = (limitMs: number) => {
    stopRunSaying((place) => stoppedByAutorun(place, limitMs / 1000))
  }

  let lastRun: DisplayRequest | null = null

  /** Stops the run, and what it left listening if it has ended by itself. */
  const stopEverything = () => {
    abandonRun()
    if (lastRun !== null) scamper.cancel(lastRun.id)
  }

  /**
   * Runs the program in the editor. What the last one showed stays until this one
   * starts, so for good if it does not compile. The Code Problems pane says why.
   * @param options.isAutomatic whether nobody has asked for it
   */
  const execute = async ({
    tracing = false,
    stepping = false,
    isAutomatic = false,
  }: { tracing?: boolean; stepping?: boolean; isAutomatic?: boolean } = {}) => {
    const ch = display()
    if (!ch) return

    const wasShown = activeRun.value?.isShown() ?? false
    const place = cancelRun()
    if (wasShown) unsaid = stoppedByEdit(place)

    const src = editor().getDoc()
    const attempt = attempts
    // The value of `resets` once the output is this run's.
    let startedAt: number | null = null
    const isCurrent = () =>
      startedAt === null ? attempt === attempts : startedAt === resets

    /** Makes room for what this run shows, if it has not yet. */
    const start = () => {
      if (startedAt !== null || !isCurrent()) return
      clearOutput({ keepsPlace: true })
      startedAt = resets
      hasRun = true
    }

    /** Ends a run of which nothing ran, as it or a file that it imports does not compile. */
    const fail = () => {
      failure.value = {
        isAsked: !isAutomatic || (failure.value?.isAsked ?? false),
        hasRun,
      }
      if (unsaid !== null) ch.report(unsaid)
      unsaid = null
      pane.value?.settle()
      onRunSettled?.(src)
    }

    const run = await scamper.execute({
      src,
      folder: folder(),
      out: ch,
      onStart: start,
      err: {
        report: (e) => {
          if (!isCurrent()) return
          // What does not compile is for the Code Problems pane. An imported file can
          // also fail as it runs, which is before the program itself starts.
          if (startedAt === null && e.phase === 'Parser') return
          start()
          ch.report(e)
          onError?.(src, e)
        },
      },
      isTracing: tracing,
      stepping,
      debug: (text) => {
        if (!isCurrent()) return
        start()
        onProbe?.(text)
      },
    })
    if (attempt !== attempts) {
      if (run) scamper.cancel(run.id)
      return
    }
    if (!run) {
      onRunScheduled?.(src)
      fail()
      return
    }

    activeRun.value = { request: run, isShown: () => startedAt !== null, show: start }
    lastRun = run
    const runId = run.id
    void run.done.then((env) => {
      // Guarded so a run that a newer one superseded says nothing: what
      // listens is about the file as it is now.
      if (currentRun.value !== runId) return
      activeRun.value = null
      if (startedAt === null) {
        fail()
        return
      }
      pane.value?.settle()
      onRunSettled?.(src, env)
    })
    onRunScheduled?.(src)
  }

  // Step controls for a stepping run (see execute({ stepping: true })). They
  // target the active run's id; no-op when nothing is running.
  const step = () => {
    const id = currentRun.value
    if (id) scamper.step(id)
  }
  const stepStmt = async () => {
    const id = currentRun.value
    if (id) await scamper.resume(id, 'statement')
  }
  const stepAll = async () => {
    const id = currentRun.value
    if (id) await scamper.resume(id, 'all')
  }
  // Stop an in-flight statement/all burst, re-pausing at the next reduction
  // (keeps the stepping session alive, unlike stopRun which cancels the run).
  const abortStep = () => {
    const id = currentRun.value
    if (id) scamper.pauseStepping(id)
  }

  return {
    currentRun,
    isTracing,
    failure,
    resetOutput,
    stopRun,
    timeOutRun,
    abandonRun,
    stopEverything,
    execute,
    step,
    stepStmt,
    stepAll,
    abortStep,
  }
}

export type ScamperSession = ReturnType<typeof createScamperSession>

const ScamperSessionKey: InjectionKey<ScamperSession> = Symbol('ScamperSession')

export function provideScamperSession(
  pane: ShallowRef<ResultsPaneType | null>,
  options: ScamperSessionOptions,
): ScamperSession {
  const session = createScamperSession(pane, options)
  provide(ScamperSessionKey, session)
  return session
}

export function useScamperSession(): ScamperSession {
  const session = inject(ScamperSessionKey)
  if (!session) {
    throw new Error(
      'Scamper session missing: call provideScamperSession() in an ancestor',
    )
  }
  return session
}
