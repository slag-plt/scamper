import { expect, test } from 'vitest'
import { MockFileSystem } from '../stubs/mock-file-system'
import * as FS from '../../src/fs'
import { runProgram } from '../harness.js'

// A recursion without an end was "Max call stack depth 10000 exceeded!", with no place and
// no name.

const LIMIT = '(set-maximum-recursion-depth! 100)\n'

const says = (name: string, place: string) => [
  'void',
  `Runtime error [${place}]: ${name} kept calling itself until 100 calls were generated. ` +
    'Check whether the function has an infinite loop.',
]

test.each([
  [
    'the function that calls itself, where it does',
    '(define up (lambda (n) (+ 1 (up (+ n 1)))))\n(up 0)',
    'up', '2:29-2:40',
  ],
  [
    'the first of two that call each other',
    '(define ping (lambda (n) (+ 1 (pong n))))\n(define pong (lambda (n) (+ 1 (ping n))))\n(ping 1)',
    'ping', '3:31-3:38',
  ],
  [
    'not a library function that was called last',
    '(define len (lambda (l) (+ 1 (len (map (lambda (x) x) l)))))\n(len (list 1 2))',
    'len', '2:30-2:57',
  ],
  [
    'not the library function that it calls itself through',
    '(define all (lambda (l) (apply + (map (lambda (x) (all l)) l))))\n(all (list 1 2))',
    'all', '2:51-2:57',
  ],
  [
    'nobody, if the function has no name',
    '((lambda (f) (f f))\n (lambda (f) (+ 1 (f f))))',
    'A function', '3:19-3:23',
  ],
  [
    'not a function that only calls the one without a name',
    '(define go (lambda (f) (+ 1 (f f))))\n(go (lambda (f) (+ 1 (f f))))',
    'A function', '3:22-3:26',
  ],
])('it blames %s', async (_, program, name, place) => {
  expect(await runProgram(LIMIT + program)).toEqual(says(name, place))
})

test('the limit is written with a comma', async () => {
  const out = await runProgram('(define up (lambda (n) (+ 1 (up n))))\n(up 0)')
  expect(out.join()).toContain('until 10,000 calls')
})

test('a place in an imported file comes with the name of that file', async () => {
  const fs = new MockFileSystem()
  await fs.saveFile('lib.scm', '(define-export up (lambda (n) (+ 1 (up n))))')
  FS.setBackend(FS.localBackend(fs))
  expect(await runProgram(`(import "lib.scm")\n${LIMIT}(up 0)`)).toEqual(
    says('up', 'lib.scm 1:36-1:41'),
  )
})
