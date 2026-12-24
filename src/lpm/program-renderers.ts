import { noteCalls } from './calls'
import { ScamperError, SuspendSignal } from './error'
import { Fiber } from './fiber'
import type { Env, ProgramRenderer, Value } from './lang'
import type { Category } from './renderers'
import { currentRun, withRun, type RunHandle } from './spawn'
import { isString, isVoid, mkAp, mkLit, mkStmtExp } from './util'

/** How long a renderer may take over one value, in milliseconds. */
const MAX_CALL_MS = 1000

/** How long renderers may take over one drawing of a value and all that is in it. */
const MAX_MS = 2000

/**
 * How often renderers are used in one drawing of a value. One that shows a value
 * with two more like it inside would otherwise have a picture that never ends.
 */
const MAX_USES = 10_000

/** What a renderer gives to show in place of a value: words, or another value. */
export type Shown = { text: string } | { value: Value }

/** The renderers that took too long. They are not used again. */
const stopped = new WeakSet<ProgramRenderer>()

/** A program at the moment it printed a value. */
interface Program {
  /** Its top level, whose renderers these are, and in which they run. */
  env: Env
  /** The call stack limit that it set for itself, if it did. */
  maxDepth?: number
  /** The run that a button or the like made by a renderer belongs to. */
  run: RunHandle
  /**
   * What its renderers gave, by the way of showing it and the value, for each
   * place that the value has in the drawing: an element can only be in one.
   */
  given: Map<string, Map<Value, Shown[]>>
}

/**
 * The renderers that a program set with `set-renderer!` (#779), for one drawing of
 * a value that it printed. Drawing cannot wait, so each runs to its end at once, on
 * a fiber of its own.
 */
export class ProgramRenderers {
  private usesLeft = MAX_USES
  private msLeft = MAX_MS
  /** How many places each list in `given` has been used for. */
  private readonly places = new Map<Shown[], number>()

  constructor(
    private readonly program: Program,
    private readonly theme = '',
  ) {}

  /**
   * @returns these renderers for another drawing of the value. They give what they
   *   gave before, so that an animation is not started twice, unless the theme is
   *   new: a renderer can ask whether the page is dark.
   */
  restart(theme = this.theme): ProgramRenderers {
    return new ProgramRenderers(this.program, theme)
  }

  /** @returns these renderers for another value that the program made. */
  forAnother(): ProgramRenderers {
    return new ProgramRenderers({ ...this.program, given: new Map() }, this.theme)
  }

  /**
   * @returns what the renderers of `category` show in place of `v`, which is the
   *   error if one fails; or undefined if none is for it, or the limits are reached.
   */
  show(v: Value, category: Category): Shown | undefined {
    if (this.usesLeft <= 0 || this.msLeft <= 0) return undefined
    const way = `${category} ${this.theme}`
    const byValue = this.program.given.get(way) ?? new Map<Value, Shown[]>()
    const given = byValue.get(v) ?? []
    const place = this.places.get(given) ?? 0
    const shown = given.at(place) ?? this.run(v, category)
    if (shown === undefined) return undefined
    given[place] = shown
    this.places.set(given, place + 1)
    this.program.given.set(way, byValue.set(v, given))
    if ('text' in shown || shown.value !== v) this.usesLeft--
    return shown
  }

  private run(v: Value, category: Category): Shown | undefined {
    try {
      return this.apply(
        v,
        this.program.env.renderers.filter(
          (r) => r.category === category && !stopped.has(r),
        ),
      )
    } catch (e) {
      return { value: e instanceof Error ? e : new ScamperError('Runtime', String(e)) }
    }
  }

  /**
   * @returns what the first of `renderers` that is for `v` gives. Another may be for
   *   that in turn, but none is used twice. None is asked about void, which shows as
   *   nothing.
   */
  private apply(v: Value, renderers: ProgramRenderer[]): Shown | undefined {
    if (isVoid(v)) return undefined
    const renderer = renderers.find((r) => this.call(r, r.accepts, v) !== false)
    if (renderer === undefined) return undefined
    const result = this.call(renderer, renderer.render, v)
    if (isString(result)) return { text: result }
    // To show a value as itself is to have it shown as usual.
    if (result === v) return { value: v }
    return this.apply(result, renderers.filter((r) => r !== renderer)) ?? { value: result }
  }

  /** @returns the value of `(fn v)`, where `fn` is a procedure of `renderer`. */
  private call(renderer: ProgramRenderer, fn: Value, v: Value): Value {
    const { env, maxDepth, run } = this.program
    const fiber = new Fiber([mkStmtExp([mkLit(fn), mkLit(v), mkAp(1)])], env)
    if (maxDepth !== undefined) fiber.setMaxCallStackDepth(maxDepth)
    const start = performance.now()
    try {
      withRun(run, () => {
        while (!fiber.isDone()) {
          if (performance.now() - start > MAX_CALL_MS) {
            stopped.add(renderer)
            throw new ScamperError(
              'Runtime',
              'a renderer took too long to show this value, so it is not used again',
            )
          }
          step(fiber)
        }
      })
    } finally {
      this.msLeft -= performance.now() - start
    }
    return fiber.lastResult
  }
}

/** Takes one step of a renderer, which can handle its own errors. */
function step(fiber: Fiber): void {
  try {
    fiber.step()
  } catch (e) {
    const error = e instanceof SuspendSignal ? cannotWait(e) : e
    if (!(error instanceof ScamperError)) throw error
    if (fiber.handleError(error)) return
    if (fiber.currentFrame) noteCalls(error, fiber.currentFrame)
    throw error
  }
}

/** The error of a renderer that called something which waits, such as `with-file`. */
function cannotWait({ modName, range }: SuspendSignal): ScamperError {
  return new ScamperError(
    'Runtime',
    'a renderer cannot wait for something else, such as a file being read',
    modName,
    range,
  )
}

/** @returns the renderers that the program `fiber` runs has set, if there are any. */
export function programRenderers(fiber: Fiber): ProgramRenderers | undefined {
  const env = fiber.topLevelEnv
  if (env.renderers.length === 0) return undefined
  return new ProgramRenderers({
    env,
    maxDepth: fiber.hasOwnCallStackDepth ? fiber.maxCallStackDepth : undefined,
    run: currentRun(),
    given: new Map(),
  })
}
