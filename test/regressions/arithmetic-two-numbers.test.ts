import { describe, expect, test } from 'vitest'
import * as L from '../../src/lpm'
import {
  prelude_eq,
  prelude_geq,
  prelude_gt,
  prelude_leq,
  prelude_lt,
  prelude_minus,
  prelude_plus,
  prelude_times,
} from '../../src/js/prelude'

// https://github.com/slag-plt/scamper/issues/793
//
// The arithmetic natives answer a call on two numbers directly, skipping their
// variadic `every` and `reduce`. That path must give exactly what the general
// one gives, down to the sign of a zero, so each is checked against the fold it
// shortcuts.

const NUMBERS = [0, -0, 1, -1, 0.5, 3, 2 ** 53, NaN, Infinity, -Infinity]

type Binary = (a: number, b: number) => L.Value

/** [native, the general path it shortcuts] */
const NATIVES: [string, Binary, Binary][] = [
  ['+', prelude_plus, (a, b) => [a, b].reduce((x, y) => x + y, 0)],
  ['-', prelude_minus, (a, b) => [a, b].reduce((x, y) => x - y)],
  ['*', prelude_times, (a, b) => [a, b].reduce((x, y) => x * y, 1)],
  ['<', prelude_lt, (a, b) => a < b],
  ['<=', prelude_leq, (a, b) => a <= b],
  ['>', prelude_gt, (a, b) => a > b],
  ['>=', prelude_geq, (a, b) => a >= b],
  ['=', prelude_eq, (a, b) => a === b],
]

describe('#793: two numbers take a shortcut that agrees with the general path', () => {
  test.for(NATIVES)('%s', ([, native, general]) => {
    for (const a of NUMBERS) {
      for (const b of NUMBERS) {
        // Object.is, so that `(+ -0.0 -0.0)` staying 0 is checked too.
        expect(Object.is(native(a, b), general(a, b)), `${String(a)}, ${String(b)}`).toBe(true)
      }
    }
  })

  // `*` has no guard of its own: its contract checks it before the native runs.
  test.for(NATIVES.filter(([name]) => name !== '*'))(
    '%s: a non-number on either side still raises the general error',
    ([name, native]) => {
      const call = native as (...xs: L.Value[]) => L.Value
      for (const args of [['a', 1], [1, 'a'], ['a', 'b']]) {
        expect(() => call(...args), String(args)).toThrow(`${name}: expected numbers`)
      }
    },
  )
})
