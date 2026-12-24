import { Fiber } from './fiber.js'
import { Blk, Closure, Env, Value } from './lang.js'
import { Range } from './range.js'

/**
 * Language services bundle together related functions that allow LPM to work
 * generically over that language. A language service is paramterized by
 * the type representing expressions over that language.
 */
export interface FiberRaiser<Exp> {
  /** Raises the given thread back to an expression */
  raise: (fiber: Fiber) => Exp
  /** Compares two expressions for equality */
  equals: (a: Exp, b: Exp) => boolean
}

/** What a call becomes in a traced run, in place of calling the function. */
export interface Unfolding {
  /** The ops to run instead of the call. */
  blk: Blk
  /** Whether the trace shows the new expression before any of it has run. */
  shown: boolean
}

/**
 * A stateful, per-run reduction stepper. `render` gives the fiber's current
 * state as the next user-visible reduction step -- syntax -- or
 * undefined to skip (an internal or repeated step); `final` gives a completed
 * statement's value as its last step, or undefined if it duplicates the last.
 * Encapsulates the language-specific raise/sugar/granularity policy so the
 * (language-generic) scheduler can drive step mode without importing it.
 *
 * `final` takes the environment the statement ran in as well as its value: a
 * value that is a function carries code, and that code's free names must
 * resolve the same way they did in the step before it, or one state renders
 * two different ways.
 *
 * `unfold` says what the call `(fn ...args)`, written at `range`, becomes, or
 * undefined if it is one step (see src/scheme/unfold.ts).
 */
export interface FiberTraceStepper {
  render: (fiber: Fiber) => Value | undefined
  final: (value: Value, env: Env) => Value | undefined
  unfold?: (fn: Closure, args: Value[], range: Range) => Unfolding | undefined
}
