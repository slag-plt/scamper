import { afterEach, expect, test, vi } from 'vitest'
import * as fs from '../../src/fs'
import { runProgram } from '../harness.js'

/** Backs {@link runProgram}'s file imports with `files`, by name. */
function mockFS(files: Record<string, string>): void {
  vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: (f: string) => Promise.resolve(f in files),
    loadFile: (f: string) => Promise.resolve(files[f]),
  } as unknown as ReturnType<typeof fs.getFS>)
}

afterEach(() => {
  vi.restoreAllMocks()
})

// Regression tests for a gap in how a library's functions found their names,
// found while adding the `gradescope` library (#404). Its work is done in
// Scamper rather than in JS, so it is the first builtin whose functions call
// names of their own module -- its private helper, and the struct constructors
// its docstrings name as contracts.
//
// An import used to copy a module's functions so that their free names resolved
// against the module rather than against whoever imported it. It only ever
// copied the bindings themselves, and a documented library function is not its
// own binding: contract insertion (scheme/contract.ts) replaces it with a
// wrapper that closes over the original, and it is the original -- reachable
// only through the wrapper's captured scopes -- that holds the calls. So every
// contract-carrying library function resolved its calls against the running
// program's scope instead. A function now has its module from the moment it is
// made (#859), and nothing is copied.

test('a library function is unaffected by a user redefining what it calls', async () => {
  // test-case (test.scm) calls prelude's `equal?` and `error` internally.
  expect(
    await runProgram(`
    (import test)
    (define equal? "not a function")
    (define error "not a function either")
    (test-case "add" (lambda (a b) (= a b)) 4 (lambda () (+ 2 2)))
    `),
  ).toEqual(['Test "add"\n✅ Passed!'])
})

test('a library function reaches its own module through a qualified import', async () => {
  // gradescope-test-suite builds structs its own module defines, which a
  // qualified import deliberately keeps out of the importer's scope.
  const [line] = await runProgram(`
  (import test)
  (import gradescope gs)
  (gs.gradescope-test-suite (list (test-result-ok "a")))
  `)
  expect(JSON.parse(line)).toEqual({
    tests: [
      {
        name: 'a',
        status: 'passed',
        score: 1,
        max_score: 1,
        output: 'Test "a"\n✅ Passed!',
      },
    ],
  })
})

// A module can capture a closure from a module it imported, and that closure has
// to keep resolving against its own module, not the capturing one.
test('a closure captured from another module keeps its own module', async () => {
  mockFS({
    'b.scm': [
      '(define secret 42)',
      '(define get-secret (lambda () secret))',
      '(export get-secret)',
    ].join('\n'),
    'a.scm': [
      '(import "b.scm" b)',
      '(define wrapper (let ([g b.get-secret]) (lambda () (g))))',
      '(export wrapper)',
    ].join('\n'),
  })
  expect(
    await runProgram(`
    (import "a.scm")
    (wrapper)
    `),
  ).toEqual(['42'])
})
