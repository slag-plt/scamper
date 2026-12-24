import { describe, expect, test } from 'vitest'
import type { Value } from '../../src/lpm'
import { ScamperError } from '../../src/lpm/error'
import TextRenderer from '../../src/lpm/renderers/text'
import { mkList, mkStruct } from '../../src/lpm/util'
import { initialize } from '../../src/scamper'
import { layoutToString } from '../../src/scheme/ast'
import {
  textLeaf,
  valueToLayout,
  valueToString,
} from '../../src/scheme/value-layout'
import { runProgramValues } from '../harness'

await initialize()

// How a value too wide for a line is broken over several (#457; see
// docs/formatting.md).

const student = (name: string, age: number, course: string) =>
  mkStruct('student', ['name', 'age', 'course'], [name, age, course])

const students = mkList(
  student('Ada', 36, 'Mathematics'),
  student('Grace', 85, 'Computer Science'),
)

/** Lays `v` out at `width` columns. */
const at = (width: number, v: Value) =>
  layoutToString(valueToLayout(v, {}, TextRenderer, textLeaf), width, 'value')

describe('a value too wide for a line', () => {
  test('is broken as the code for it would be, one argument on each', () => {
    expect(at(60, students)).toBe(
      `(list (student "Ada" 36 "Mathematics")
      (student "Grace" 85 "Computer Science"))`,
    )
    expect(at(36, students)).toBe(
      `(list (student "Ada"
               36
               "Mathematics")
      (student "Grace"
               85
               "Computer Science"))`,
    )
  })

  test('has as many simple items on a line as fit', () => {
    const numbers = Array.from({ length: 12 }, (_, i) => i * 10)
    expect(at(26, mkList(...numbers))).toBe(
      `(list 0 10 20 30 40 50 60
      70 80 90 100 110)`,
    )
    expect(at(29, mkList(...numbers))).toBe(
      `(list 0 10 20 30 40 50 60 70
      80 90 100 110)`,
    )
    // The bracket at the end takes a column too.
    const long = mkList(1, 'abcdefghijklmnopqr')
    expect(at(29, long)).toBe('(list 1 "abcdefghijklmnopqr")')
    expect(at(28, long)).toBe('(list 1\n      "abcdefghijklmnopqr")')
  })

  test('has the pairs of a map whole, one on each line', () => {
    expect(at(40, { name: 'Ada', scores: mkList(95, 88, 91), done: true })).toBe(
      `{"name" "Ada"
 "scores" (list 95 88 91)
 "done" #t}`,
    )
  })

  test('is laid out for 80 columns unless told otherwise', () => {
    const lines = valueToString(Array.from({ length: 200 }, (_, i) => i)).split('\n')
    const widest = Math.max(...lines.map((line) => line.length))
    expect(widest).toBeGreaterThan(76)
    expect(widest).toBeLessThanOrEqual(80)
  })

  test('takes nothing from the name of a struct but its length', () => {
    // As code, a `cond` always breaks, and a `let` is indented by two.
    expect(at(80, mkStruct('cond', ['a', 'b'], [1, 2]))).toBe('(cond 1 2)')
    expect(at(26, mkStruct('let', ['a', 'b'], ['abcdefghij', 'klmnopqrst']))).toBe(
      '(let "abcdefghij"\n     "klmnopqrst")',
    )
  })
})

test('a form is only broken if its arguments have a third of the line', () => {
  const v = mkStruct('classmates', ['name', 'age'], ['a name that is long', 18])
  expect(at(18, v)).toBe('(classmates "a name that is long"\n            18)')
  expect(at(17, v)).toBe('(classmates "a name that is long" 18)')
})

test('no line starts with a word that does not fit', () => {
  const values = [
    mkList(...[1, 2, 3].map((i) => mkStruct('measurement', ['i', 'x'], [i, i / 7]))),
    { measurements: mkList(1 / 7, 2 / 7), done: true },
    mkList(1, 'https://scamper.cs.grinnell.edu/latest/', 2),
    mkList(mkStruct('a', ['x', 'y'], [1, mkStruct('university-student', [], [])])),
    students,
  ]
  const isBroken = new Set<number>()
  for (const [i, v] of values.entries()) {
    for (let width = 1; width <= 80; width++) {
      const [, ...lines] = at(width, v).split('\n')
      if (lines.length > 0) isBroken.add(i)
      for (const line of lines) {
        expect(/^ *\S+/.exec(line)?.[0].length).toBeLessThanOrEqual(width)
      }
    }
  }
  expect(isBroken.size).toBe(values.length)
  expect(at(37, values[0])).toBe(`(list (measurement 1 0.14285714285714285)
      (measurement 2 0.2857142857142857)
      (measurement 3 0.42857142857142855))`)
})

test('a value nested deep does not run off to the right', () => {
  const chain = Array.from({ length: 300 }).reduce<Value>(
    (next, _, i) => mkStruct('node', ['value', 'next'], [i, next]),
    null,
  )
  const lines = valueToString(chain).split('\n')
  expect(lines[1]).toBe('      (node 298')
  // The last line has all that there is no room to break.
  expect(lines.at(-1)?.search(/\S/)).toBeLessThanOrEqual(54)
  expect(valueToString(chain).replace(/\s+/g, ' ')).toBe(TextRenderer.render(chain))
})

test('no value changes but for its line breaks', async () => {
  const values = await runProgramValues(`
    (import image)
    (struct empty ())
    "two\\nlines"
    ""
    #\\a
    null
    (vector)
    {}
    (empty)
    (pair 1 (list #t #f))
    (list (circle 20 "solid" "red") (rgb 1 2 3))
    (vector (lambda (x) x) list void)
    (define v (vector 1 2 3))
    (vector-set! v 1 v)
    v`)
  for (const v of [...values, undefined, students, new ScamperError('Runtime', 'no')]) {
    expect(valueToString(v).replace(/\n\s*/g, ' ')).toBe(TextRenderer.render(v))
  }
})
