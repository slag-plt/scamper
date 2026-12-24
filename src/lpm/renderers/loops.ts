import type { Shown } from '../program-renderers.js'
import { Value } from '../lang.js'
import * as U from '../util.js'

/** What stands for a value with a loop in it that has been drawn already. */
export const CIRCULAR = '[circular]'

/** How many values may be shown as something else, each inside the last. */
const MAX_NESTED = 100

/**
 * Makes a function that draws a value and, through itself, those inside it:
 * what `replace` gives to show in its place, or else the value, as `usual`
 * draws it.
 *
 * It is safe for values that hold themselves (#812). A value with a loop in it
 * is drawn only once: where it is met again, `CIRCULAR` takes its place. Inside
 * itself, drawing it would never end. Elsewhere, the cells of a maze that link
 * to each other would be drawn once for every path through the maze.
 *
 * @param usual draws one value, using the function returned here for the values
 *   inside it.
 * @param text draws words.
 */
export function mkDraw<T, Args extends unknown[] = []>(
  replace: (v: Value, ...args: Args) => Shown | undefined,
  usual: (v: Value, ...args: Args) => T,
  text: (words: string) => T,
): (v: Value, ...args: Args) => T {
  /** The values being drawn, each with how often it was met again inside itself. */
  const enclosing = new Map<Value, number>()
  const drawn = new Set<Value>()
  let loops = 0
  let nested = 0

  /** Draws `v` with `draw`, unless this meets it again. */
  const drawOnce = (v: Value, draw: () => T): T => {
    const met = enclosing.get(v)
    if (met !== undefined || drawn.has(v)) {
      if (met !== undefined) enclosing.set(v, met + 1)
      loops++
      return text(CIRCULAR)
    }
    const before = loops
    enclosing.set(v, 0)
    const result = draw()
    enclosing.delete(v)
    if (loops > before) drawn.add(v)
    return result
  }

  return (v, ...args) =>
    drawOnce(v, () => {
      const shown = nested < MAX_NESTED ? replace(v, ...args) : undefined
      if (shown !== undefined && 'text' in shown) return text(shown.text)
      if (shown === undefined || shown.value === v) return usual(v, ...args)
      nested++
      const result = drawOnce(shown.value, () => {
        const inside = usual(shown.value, ...args)
        // That `v` is shown with itself inside does not mean that either has a loop.
        loops -= enclosing.get(v) ?? 0
        return inside
      })
      nested--
      return result
    })
}

/** @returns the values that the renderers draw inside `v`. */
function partsOf(v: Value): Value[] {
  if (U.isArray(v)) return v
  if (U.isList(v)) return U.listToVector(v)
  if (U.isStruct(v)) return U.getFieldsOfStruct(v).map((f) => v[f])
  if (U.isObj(v)) return Object.values(v)
  return []
}

/**
 * @returns whether `v`, or a value anywhere inside it, holds itself. It keeps
 *   its own stack rather than recurring, so no value is too deep for it.
 */
export function hasLoop(v: Value): boolean {
  const enclosing = new Set<Value>()
  const finished = new Set<Value>()
  const stack = [v]
  while (stack.length > 0) {
    const top = stack[stack.length - 1]
    if (enclosing.has(top) || finished.has(top)) {
      // Back at a value after looking at everything inside it.
      stack.pop()
      enclosing.delete(top)
      finished.add(top)
    } else {
      enclosing.add(top)
      for (const part of partsOf(top)) {
        if (enclosing.has(part)) return true
        if (!finished.has(part)) stack.push(part)
      }
    }
  }
  return false
}
