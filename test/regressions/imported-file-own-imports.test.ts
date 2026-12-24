import { afterEach, describe, expect, test, vi } from 'vitest'
import * as fs from '../../src/fs'
import { reductionTrace, runProgram } from '../harness.js'

// https://github.com/slag-plt/scamper/issues/859
//
// A function that an imported file exports saw the definitions of its own file,
// but the imports of the file that called it. So a library that only the helper
// imported was "Variable not found", and one that both files had a different
// version of was silently the wrong one.

/** Runs `src` with `how`, its imports read from `files`, by name. */
function run(
  files: Record<string, string>,
  src: string,
  how: (src: string) => Promise<string[]> = runProgram,
): Promise<string[]> {
  vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: (f: string) => Promise.resolve(f in files),
    loadFile: (f: string) => Promise.resolve(files[f]),
  } as unknown as ReturnType<typeof fs.getFS>)
  return how(src)
}

afterEach(() => {
  vi.restoreAllMocks()
})

describe("an imported file's functions use that file's own imports (#859)", () => {
  const HELPER = `(import music)
(define secret 7)
(define-export f (lambda () secret))
(define-export g (lambda () (pitch? "A")))`

  test('a library that only it imports', async () => {
    expect(await run({ 'helper.scm': HELPER }, '(import "helper.scm")\n(f)\n(g)'))
      .toEqual(['7', '#t'])
  })

  test('when it is imported under a name, even the name of that library', async () => {
    expect(await run({ 'helper.scm': HELPER }, '(import "helper.scm" h)\n(h.g)'))
      .toEqual(['#t'])
    expect(
      await run({ 'helper.scm': HELPER }, '(import "helper.scm" music)\n(music.g)'),
    ).toEqual(['#t'])
  })

  test('a library that it imports under a name', async () => {
    const files = {
      'helper.scm': '(import music m)\n(define-export g (lambda () (m.pitch? "A")))',
    }
    expect(await run(files, '(import "helper.scm")\n(g)')).toEqual(['#t'])
    // The program's own use of that name is another library.
    expect(await run(files, '(import image m)\n(import "helper.scm")\n(g)'))
      .toEqual(['#t'])
  })

  test('another file, and what that file imports in turn', async () => {
    const files = {
      'low.scm': '(define three 3)\n(define-export low (lambda (x) (+ x three)))',
      'mid.scm': '(import "low.scm")\n(define-export mid (lambda (x) (low x)))',
      'top.scm': '(import "mid.scm")\n(define-export top (lambda (x) (mid x)))',
    }
    expect(await run(files, '(import "top.scm")\n(top 1)')).toEqual(['4'])
  })

  test('from inside a list, or a function made by compose', async () => {
    const files = {
      'helper.scm': `(import music)
(define secret 7)
(define add (lambda (n) (+ n secret)))
(define-export fs (list (lambda () secret) (lambda () (pitch? "A"))))
(define-export add-twice (compose add add))`,
    }
    expect(
      await run(
        files,
        '(import "helper.scm")\n((car fs))\n((car (cdr fs)))\n(add-twice 1)',
      ),
    ).toEqual(['7', '#t', '15'])
  })

  test('its own, not one of the same name that the program imports', async () => {
    const files = {
      'a.scm': '(define-export name (lambda () "a"))',
      'b.scm': '(define-export name (lambda () "b"))',
      'helper.scm': '(import "a.scm")\n(define-export use (lambda () (name)))',
    }
    expect(
      await run(files, '(import "b.scm")\n(import "helper.scm")\n(use)\n(name)'),
    ).toEqual(['"a"', '"b"'])
    expect(
      await run(files, '(import "helper.scm")\n(import "b.scm")\n(use)\n(name)'),
    ).toEqual(['"a"', '"b"'])
  })
})

describe("an imported file's functions use nothing of the program's (#859)", () => {
  test('not a library that the file itself does not import', async () => {
    const files = { 'helper.scm': '(define-export g (lambda () (pitch? "A")))' }
    expect(await run(files, '(import music)\n(import "helper.scm")\n(g)')).toEqual([
      expect.stringContaining('Variable not found: pitch?'),
    ])
  })

  test('and a trace shows the values of their own names', async () => {
    const files = {
      'helper.scm': `(define secret 7)
(define-export adder (lambda (n) (lambda (x) (+ x n secret))))`,
    }
    const trace = await run(
      files,
      '(import "helper.scm")\n(define secret 99)\n(map (adder 1) (list 1 2))',
      reductionTrace,
    )
    expect(trace).toContain('(map (lambda (x) (+ x 1 7)) (list 1 2))')
    expect(trace.at(-1)).toBe('(list 9 10)')
  })

  test('but those of the program in a function that the program gave them', async () => {
    const files = {
      'helper.scm': `(define k 99)
(define-export all (lambda (fs) (lambda (x) (map (lambda (f) (f x)) fs))))`,
    }
    const trace = await run(
      files,
      '(import "helper.scm")\n(define k 10)\n(map (all (list (lambda (x) (+ x k)))) (list 1 2))',
      reductionTrace,
    )
    expect(trace.join('\n')).toContain('(lambda (x) (+ x 10))')
    expect(trace.join('\n')).not.toContain('99')
    expect(trace.at(-1)).toBe('(list (list 11) (list 12))')
    // The same with a library, which has a `pi` of its own.
    const libTrace = await reductionTrace(
      '(define pi 3)\n(filter (any-of (lambda (x) (> x pi))) (list 4))')
    expect(libTrace.join('\n')).toContain('(> x 3)')
    expect(libTrace.join('\n')).not.toContain('3.14')
  })
})

describe("a file's exports do not reach into other modules (#859)", () => {
  test('nor rename a library function', async () => {
    const helper = { 'helper.scm': '(import reactive)\n(define-export mouse on-mouse-click)' }
    expect(await run(helper, '(import "helper.scm")\nmouse')).toEqual([
      '[Function: on-mouse-click]',
    ])
    expect(await runProgram('(import reactive)\non-mouse-click')).toEqual([
      '[Function: on-mouse-click]',
    ])
  })

  const files = { 'bad.scm': '(define-export car 5)\n(define-export with-handler 5)' }

  test('another file still has the standard library', async () => {
    expect(
      await run(
        { ...files, 'm.scm': '(define-export second (lambda (l) (car (cdr l))))' },
        '(import "bad.scm")\n(import "m.scm")\n(second (list 1 2 3))',
      ),
    ).toEqual(['2'])
  })

  test('so does a library', async () => {
    expect(
      await run(
        files,
        '(import "bad.scm")\n(import test)\n(test-result? (test-case "x" = 1 (lambda () 1)))',
      ),
    ).toEqual(['#t'])
  })
})
