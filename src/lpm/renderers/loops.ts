import { Value } from '../lang.js'
import * as U from '../util.js'

/** What stands for a value with a loop in it that has been drawn already. */
export const CIRCULAR = '[circular]'

/**
 * Makes `draw` safe for values that hold themselves (#812). A value with a loop
 * in it is drawn only once: where it is met again, `circular` takes its place.
 * Inside itself, drawing it would never end. Elsewhere, the cells of a maze that
 * link to each other would be drawn once for every path through the maze.
 *
 * @param draw draws one value, using the function returned here for the values
 *   inside it. It is given any further arguments of that function's.
 */
export function breakLoops<T, Args extends unknown[] = []>(
  draw: (v: Value, ...args: Args) => T,
  circular: () => T,
): (v: Value, ...args: Args) => T {
  const enclosing = new Set<Value>()
  const drawn = new Set<Value>()
  let loops = 0
  return (v, ...args) => {
    if (enclosing.has(v) || drawn.has(v)) {
      loops++
      return circular()
    }
    const before = loops
    enclosing.add(v)
    const result = draw(v, ...args)
    enclosing.delete(v)
    if (loops > before) drawn.add(v)
    return result
  }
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
