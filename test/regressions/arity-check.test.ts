import { expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/141

test('arity-check', async () => {
  expect(await runProgram(`
  (define f
    (lambda (x y z)
      (+ x y z)))
  
  (f 1 2 3)
  (f 1 2)
  (f)
  (f 1 2 3 4)
  `)).toEqual([
    '6',
    'Runtime error [6:3-6:9]: (f) expected 3 arguments, received 2',
    'Runtime error [7:3-7:5]: (f) expected 3 arguments, received 0',
    'Runtime error [8:3-8:13]: (f) expected 3 arguments, received 4',
  ])
})
