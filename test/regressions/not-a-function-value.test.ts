import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/800
//
// Calling something that is not a procedure printed it as JSON of the runtime's
// own representation: `{"##scamperTag##":"struct","##structKind##":"pair",...}`
// for a pair, and a closure's compiled ops for a list that held one. The value
// now goes through the text renderer, so it reads as it does when displayed --
// custom renderers included, which `toString` knows nothing of.

describe('#800: "Not a function or closure" shows the value as Scamper code', () => {
  test.for([
    ['void', '(void)', '[1:1-1:6]', 'void'],
    ['a boolean', '(#t)', '[1:1-1:4]', '#t'],
    ['a string', '("hi" 1)', '[1:1-1:8]', '"hi"'],
    ['a character', '(#\\a 1)', '[1:1-1:7]', '#\\a'],
    ['a pair', '((pair 1 2) 3)', '[1:1-1:14]', '(pair 1 2)'],
    ['a list', '((list 1 2) 0)', '[1:1-1:14]', '(list 1 2)'],
    ['a vector', '((vector 1 2) 0)', '[1:1-1:16]', '(vector 1 2)'],
    ['a map', '({"a" 1} "a")', '[1:1-1:13]', '{"a" 1}'],
    ['a struct', '(struct point (x y))\n((point 1 2) 0)', '[2:1-2:15]', '(point 1 2)'],
    [
      'a list holding a closure',
      '(let ([f (lambda (x) x)]) ((list f) 1))',
      '[1:27-1:38]',
      '(list [Function: ##anonymous##])',
    ],
  ])('%s', async ([, src, range, shown]) => {
    expect(await runProgram(src)).toEqual([
      `Runtime error ${range}: Not a function or closure: ${shown}`,
    ])
  })

  test('a value with a text renderer of its own', async () => {
    const result = '(test-case "adds" equal? 2 (lambda () (+ 1 1)))'
    const [displayed, error] = await runProgram(
      `(import test)\n${result}\n(${result} 1)`)
    expect(displayed).toBe('Test "adds"\n✅ Passed!')
    expect(error).toBe(
      `Runtime error [3:1-3:51]: Not a function or closure: ${displayed}`)
  })
})
