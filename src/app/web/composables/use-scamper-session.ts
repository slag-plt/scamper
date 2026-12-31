import {
  computed,
  inject,
  type InjectionKey,
  provide,
  ref,
  shallowRef,
  type ShallowRef,
} from 'vue'
import Scamper, { type DisplayRequest } from '../../../scamper'
import type { ScamperError } from '../../../lpm'
import type { Env } from '../../../lpm/lang'
import type { ResultsPaneType } from './use-results-pane'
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
  { editor, folder, onRunScheduled, onRunSettled, onError, onProbe, onReset }: ScamperSessionOptions,
) {
  const activeRun = ref<DisplayRequest | null>(null)
  const scamper = Scamper.getInstance()

  const currentRun = computed(() => activeRun.value?.id ?? null)
  const isTracing = computed(() => activeRun.value?.tracing ?? false)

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

  /** Set while the code does not compile. The output stays as it was then. */
  const failure = shallowRef<CompileFailure | null>(null)

  /** @param options.keepsPlace whether the output stays scrolled, as the same file runs again */
  function clearOutput(options?: { keepsPlace?: boolean }) {
    resets++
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

  const cancelRun = () => {
    attempts++
    const run = activeRun.value
    if (!run) return
    scamper.cancel(run.id)
    activeRun.value = null
  }

  const stopRun = () => {
    cancelRun()
    pane.value?.settle()
  }

  let lastRun: DisplayRequest | null = null

  /** Stops the run, and what it left listening if it has ended by itself. */
  const stopEverything = () => {
    stopRun()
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

    cancelRun()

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
      // One that was still running has been stopped for this one.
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

    activeRun.value = run
    lastRun = run
    const runId = run.id
    void run.done.then((env) => {
      // Guarded so a run that a newer one superseded says nothing: what
      // listens is about the file as it is now.
      if (activeRun.value?.id !== runId) return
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
