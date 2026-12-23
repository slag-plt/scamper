import { expect, test } from 'vitest'
import { runProgram } from './harness.js'

/** Runs `exprs` with a procedure that shows the arguments it was given. */
const run = (exprs: string) => runProgram(`
  (import section)
  (define two (lambda (a b) (list a b)))
  (define three (lambda (a b c) (list a b c)))
  ${exprs}
`)

// Every letter is an argument: `v` is given to Sf, and `*` to what it returns.
const NAMES = ['*v', 'v*', '*vv', 'v*v', 'vv*', '**v', '*v*', 'v**']

test.each(NAMES)('Sf%s puts each argument in its place', async (name) => {
  const args = Array.from(name, (kind, i) => ({ kind, value: String(i + 1) }))
  const pick = (kind: string) =>
    args.filter((a) => a.kind === kind).map((a) => a.value).join(' ')
  const f = args.length === 2 ? 'two' : 'three'
  expect(await run(`((Sf${name} ${f} ${pick('v')}) ${pick('*')})`)).toEqual([
    `(list ${args.map((a) => a.value).join(' ')})`,
  ])
})

test('Sf*v and Sfv* agree with r-s and l-s', async () => {
  expect(await run(`
    (equal? ((Sf*v - 1) 10) ((r-s - 1) 10))
    (equal? ((Sfv* - 1) 10) ((l-s - 1) 10))
  `)).toEqual(['#t', '#t'])
})

test('a section can be mapped over a list', async () => {
  expect(await run('(map (Sf*v - 1) (list 1 2 3))')).toEqual(['(list 0 1 2)'])
})

test('only a procedure can be sectioned', async () => {
  const [error] = await run('(Sf*v 3 4)')
  expect(error).toContain(
    '(Sf*v) expected a procedure as the first argument, received 3',
  )
})
