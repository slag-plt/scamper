import { Fiber } from '../lpm/fiber.js'
import { Env, Value } from '../lpm/lang.js'
import type { FiberTraceStepper } from '../lpm/raiser.js'
import TextRenderer from '../lpm/renderers/text.js'
import {
  isTraceOutput,
  isTraceStart,
  TRACE_MARKER,
  type TraceOutput,
  type TraceStart,
} from '../lpm/trace/index.js'
import { DEFAULT_FORMAT_MODE, PRINT_WIDTH } from './style.js'
import { Exp, expToLayout, expToString, layoutToString } from './ast.js'
import { sugarExpr } from './sugar.js'
import { raiseFiber, valueToExp } from './raise.js'
import { unfold } from './unfold.js'

// The fiber's current state as a user-visible reduction expression (with its
// rendering), or undefined to skip. A step is hidden while any hidden frame is
// on the stack -- a call into a library/import function reduces atomically, so
// its internals (and any user callback it drives) never surface, unless it
// unfolds into an expression instead (see unfold.ts) -- while the
// user's own module/local functions, including recursive calls, are stepped
// into. The shield covers the call's whole dynamic extent, tail calls included:
// a replacement frame inherits it (see Frame.hidden). Internal `##...##` states
// are never surfaced either.
function visibleReduction(fiber: Fiber): { exp: Exp; str: string } | undefined {
  // No frames means we're at a statement boundary with nothing to raise.
  if (fiber.frames.length === 0 || fiber.isHidden()) {
    return undefined
  }
  const exp = sugarExpr(raiseFiber(fiber))
  const str = expToString(exp)
  return str.includes('##') ? undefined : { exp, str }
}

/**
 * Builds a stateful reduction stepper -- the shared source of truth for the
 * step-by-step trace. `render` raises + sugars the fiber's current state to the
 * next user-visible reduction (deduping consecutive repeats); `final` renders a
 * completed statement's value as its last step. Structurally a
 * `FiberTraceStepper` (see src/lpm/raiser.ts), so the scheduler can drive this
 * policy -- for a batch trace (`scamper --trace`) or the IDE's step mode --
 * without importing src/scheme.
 *
 * @param unfolds says whether library calls unfold at this point of the run
 */
export function makeTraceStepper(unfolds: () => boolean = () => true): {
  render: (fiber: Fiber) => Exp | undefined
  final: (value: Value, env: Env) => Exp | undefined
  unfold: NonNullable<FiberTraceStepper['unfold']>
} {
  let last: string | undefined
  return {
    render(fiber) {
      const r = visibleReduction(fiber)
      if (r === undefined || r.str === last) return undefined
      last = r.str
      return r.exp
    },
    final(value, env) {
      // An anonymous closure has no name to report, and `[Function:
      // ##anonymous##]` is not one (#569): show the lambda it was written as,
      // sugared exactly as a reduction step is -- and raised against the same
      // environment, so no value spells itself differently here.
      const exp = sugarExpr(valueToExp(value, env))
      const str = expToString(exp)
      if (str === last) return undefined
      last = str
      return exp
    },
    unfold: (fn, args, range) =>
      unfolds() ? unfold(fn, args, range) : undefined,
  }
}

/** @returns the expression that a step of a trace shows, if `v` is a step. */
export const traceStepExp = (v: Value | undefined): Exp | undefined =>
  isTraceStart(v) || isTraceOutput(v) ? (v.output as Exp) : undefined

// The console breaks a step's lines by the same rules as the panes. The marker
// counts toward the line, so lines after the first sit under the form.
TextRenderer.registerCustomRenderer(isTraceStart, (v) =>
  stepToString(v as TraceStart, 0),
)
TextRenderer.registerCustomRenderer(
  isTraceOutput,
  (v) => TRACE_MARKER + stepToString(v as TraceOutput, TRACE_MARKER.length),
)

/** Lays out a step that starts at column `col`. */
function stepToString(step: TraceStart | TraceOutput, col: number): string {
  const layout = expToLayout(step.output as Exp)
  return layoutToString(layout, PRINT_WIDTH, DEFAULT_FORMAT_MODE, col)
}
