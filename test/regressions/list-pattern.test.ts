import { describe, expect, test } from 'vitest'
import { reductionTrace, runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/867
//
// A constructor pattern matched only a struct of its name. `list` and `vector`
// are functions, so `(list x y)` never matched a list, though a list prints in
// that form: the match ran out of branches, or silently took a later one.

/** @returns what `(match value [pat body] [_ "other"])` displays */
const matched = async (value: string, pat: string, body: string): Promise<string[]> =>
  runProgram(`(match ${value} [${pat} ${body}] [_ "other"])`)

describe('a (list ...) pattern matches a list of that many elements (#867)', () => {
  test('the program from the issue', async () => {
    expect(await runProgram('(match (list 1 2)\n  [(list x y) (+ x y)])')).toEqual(['3'])
  })

  test.each([
    ['the empty list', 'null', '(list)', '"empty"', '"empty"'],
    ['one element', '(list 7)', '(list x)', 'x', '7'],
    ['a list made with cons', '(cons 1 (cons 2 null))', '(list x y)', '(+ x y)', '3'],
    ['literals and wildcards', '(list 1 "a" #t)', '(list 1 "a" _)', '"yes"', '"yes"'],
    ['a list in a list', '(list 1 (list 2 3))', '(list a (list b c))', '(+ a b c)', '6'],
    ['a list in a pair', '(pair (list 1 2) 3)', '(pair (list a b) c)', '(+ a b c)', '6'],
    ['the tail of a cons', '(list 1 2 3)', '(cons a (list b c))', '(+ a b c)', '6'],
    ['an element that is void', '(list void)', '(list _)', '"yes"', '"yes"'],
  ])('%s', async (_, value, pat, body, expected) => {
    expect(await matched(value, pat, body)).toEqual([expected])
  })

  test.each([
    ['a longer list', '(list 1 2 3)', '(list x y)'],
    ['a much longer list', '(range 100000)', '(list x y)'],
    ['a shorter list', '(list 1)', '(list x y)'],
    ['the empty list', 'null', '(list x)'],
    ['a list, by (list)', '(list 1)', '(list)'],
    ['an element that differs', '(list 1 2)', '(list x 3)'],
    ['a vector', '[1 2]', '(list x y)'],
    ['a pair', '(pair 1 2)', '(list x y)'],
    ['a number', '5', '(list x)'],
    ['void', 'void', '(list)'],
  ])('does not match: %s', async (_, value, pat) => {
    expect(await matched(value, pat, '"matched"')).toEqual(['"other"'])
  })

  test('in a let', async () => {
    expect(await runProgram('(let ([(list a b) (list 1 2)]) (+ a b))')).toEqual(['3'])
  })

  test('a let that does not match says so', async () => {
    expect(await runProgram('(let ([(list a b) (list 1)]) a)')).toEqual([
      'Runtime error [1:8-1:17]: let: value did not match pattern (list a b)',
    ])
  })

  test('a trace shows the pattern as it was written', async () => {
    expect(await reductionTrace('(match (list 1 2) [(list x y) (+ x y)])')).toEqual([
      '(match (list 1 2) [(list x y) (+ x y)])',
      '(+ 1 2)',
      '3',
    ])
  })
})

describe('a (vector ...) pattern matches what [...] does (#867)', () => {
  test.each([
    ['its elements', '[1 2]', '(vector x y)', '(+ x y)', '3'],
    ['no elements', '[]', '(vector)', '"empty"', '"empty"'],
    ['a list in a vector', '[1 (list 2)]', '(vector a (list b))', '(+ a b)', '3'],
    ['not a longer vector', '[1 2 3]', '(vector x y)', '"matched"', '"other"'],
    ['not a list', '(list 1 2)', '(vector x y)', '"matched"', '"other"'],
  ])('%s', async (_, value, pat, body, expected) => {
    expect(await matched(value, pat, body)).toEqual([expected])
  })
})

describe('the other patterns are as they were (#867)', () => {
  test.each([
    ['cons', '(list 1 2)', '(cons h t)', 't', '(list 2)'],
    ['cons does not match null', 'null', '(cons h t)', 'h', '"other"'],
    ['null', 'null', 'null', '"empty"', '"empty"'],
    ['pair', '(pair 1 2)', '(pair a b)', '(+ a b)', '3'],
    ['a vector', '[1 2]', '[x y]', '(+ x y)', '3'],
    ['a vector does not match a list', '(list 1 2)', '[x y]', 'x', '"other"'],
  ])('%s', async (_, value, pat, body, expected) => {
    expect(await matched(value, pat, body)).toEqual([expected])
  })

  test("a program's own struct", async () => {
    expect(
      await runProgram('(struct point (x y))\n(match (point 1 2) [(point a b) (+ a b)])'),
    ).toEqual(['3'])
  })

  test("a program's own struct named list or vector", async () => {
    expect(
      await runProgram(`
(struct list (a b))
(struct vector (x y))
(match (list 1 2) [(list a b) (+ a b)])
(match (vector 3 4) [(vector x y) (+ x y)])
`),
    ).toEqual(['3', '7'])
  })

  test('a struct named vector does not stop its pattern matching a vector', async () => {
    expect(
      await runProgram(`
(struct vector (x y))
(define kind (lambda (v) (match v [(vector x y) "both"] [_ "other"])))
(kind [1 2])
(kind (vector 1 2))
(kind [1 2 3])
`),
    ).toEqual(['"both"', '"both"', '"other"'])
  })

  test('a struct named list with another number of fields', async () => {
    expect(
      await runProgram(
        '(struct list (a b c))\n(match (list 1 2 3) [(list a b) "two"] [(list a b c) "three"])',
      ),
    ).toEqual(['"three"'])
  })

  test('a struct named cons is not a list to take apart', async () => {
    expect(
      await runProgram(
        '(struct cons (first rest))\n(match (cons 1 2) [(list x y) x] [_ "other"])\n"after"',
      ),
    ).toEqual(['"other"', '"after"'])
  })
})
