import { afterEach, describe, expect, test, vi } from 'vitest'
import * as fs from '../../src/fs'
import { ScamperDiagnostic } from '../../src/scheme/diagnostic'
import { expandProgram } from '../../src/scheme/expansion'
import { parseProgramFromSource } from '../../src/scheme/lezer-bridge'
import { scopeCheckProgram } from '../../src/scheme/scope'

// https://github.com/slag-plt/scamper/issues/870
//
// A pattern (name p1 ... pk) matches a struct called `name`. One that names
// anything else, such as a misspelled struct or a function, never matched, and
// nothing said so: the match went on to another branch.

/** @returns the editor's warnings about `src`, its imports read from `files` */
async function warnings(src: string, files: Record<string, string> = {}): Promise<string[]> {
  vi.spyOn(fs, 'getFS').mockReturnValue({
    fileExists: (f: string) => Promise.resolve(f in files),
    loadFile: (f: string) => f in files
      ? Promise.resolve(files[f])
      : Promise.reject(new Error(`no such file: ${f}`)),
  } as unknown as ReturnType<typeof fs.getFS>)
  const diagnostics: ScamperDiagnostic[] = []
  await scopeCheckProgram(diagnostics, expandProgram(parseProgramFromSource(diagnostics, src)))
  return diagnostics.map((d) => d.message)
}

afterEach(() => {
  vi.restoreAllMocks()
})

const never = (name: string) => `No struct is named '${name}', so this pattern never matches`

describe('a pattern that names no struct gets a warning (#870)', () => {
  test('a misspelled name', async () => {
    expect(await warnings('(match (list 1 2) [(cosn x y) x] [_ 0])')).toEqual([never('cosn')])
  })

  test('a function that does not make a struct', async () => {
    expect(await warnings('(match (list 1 2) [(append a b) a] [_ 0])')).toEqual([never('append')])
    expect(await warnings('(define pt (lambda (x) x))\n(match 1 [(pt x) x] [_ 0])'))
      .toEqual([never('pt')])
  })

  test('inside another pattern, and in a let', async () => {
    expect(await warnings('(match null [(cons [(piar a b)] _) a] [_ 0])')).toEqual([never('piar')])
    expect(await warnings('(let ([(piar a b) (pair 1 2)]) a)')).toEqual([never('piar')])
  })
})

test('a pattern with the wrong number of fields gets a warning (#870)', async () => {
  expect(await warnings('(struct point (x y))\n(match (point 1 2) [(point x) x] [_ 0])'))
    .toEqual(["Struct 'point' has 2 fields, so this pattern never matches"])
  expect(await warnings('(match (list 1) [(cons x) x] [_ 0])'))
    .toEqual(["Struct 'cons' has 2 fields, so this pattern never matches"])
  expect(await warnings('(struct box (x))\n(let ([(box) (box 1)]) 0)'))
    .toEqual(["Struct 'box' has 1 field, so this pattern never matches"])
})

test('a struct can share its name with another, with more or fewer fields (#870)', async () => {
  const files = {
    'one.scm': '(struct box (x))\n(define-export one (box 1))',
    'two.scm': '(struct box (x y))\n(define-export two (box 1 2))',
  }
  const imports = '(import "two.scm")\n(import "one.scm")\n'
  expect(await warnings(`${imports}(match one [(box x) x] [(box x y) y])`, files)).toEqual([])
  expect(await warnings(`${imports}(match one [(box) 0] [_ 1])`, files))
    .toEqual(["Struct 'box' has 1 or 2 fields, so this pattern never matches"])
  // The tree library has a node too, with three fields.
  expect(await warnings(
    '(import tree t)\n(struct node (l r))\n(match 1 [(node l r) l] [(node l r v) v] [_ 0])',
  )).toEqual([])
  // As before, a list pattern still matches a list (#867).
  expect(await warnings('(struct list (a))\n(match 1 [(list a b) a] [_ 0])'))
    .not.toContainEqual(expect.stringContaining('never matches'))
})

describe('a pattern that can match does not (#870)', () => {
  test('pairs, lists and vectors', async () => {
    expect(await warnings(
      '(match 1 [(cons a b) a] [(pair a b) a] [(list a) a] [(vector a) a] [_ 0])',
    )).toEqual([])
  })

  test("the program's own structs, wherever they are defined", async () => {
    expect(await warnings('(match 1 [(point x y) x] [_ 0])\n(struct point (x y))')).toEqual([])
  })

  test("a library's structs, also one that no name stands for", async () => {
    expect(await warnings('(import tree)\n(match (leaf) [(leaf) 0] [(node l r v) v])')).toEqual([])
    expect(await warnings('(match 1 [(event-mouse-click btn x y) x] [_ 0])')).toEqual([])
  })

  test('a struct of an imported file, though the file does not export it', async () => {
    const files = {
      'low.scm': '(struct low (x))\n(define-export make-low (lambda () (low 1)))',
      'mid.scm': '(import "low.scm")\n(struct mid (x))\n(export make-low)',
    }
    expect(await warnings('(import "mid.scm")\n(match (make-low) [(low x) x] [(mid x) x])', files))
      .toEqual([])
    expect(await warnings('(match 1 [(low x) x] [_ 0])', files)).toEqual([never('low')])
  })

  test('a struct that is still being typed', async () => {
    const use = '(match 1 [(point x y) x] [_ 0])'
    for (const half of ['(struct point (x', '(struct point)', '(struct point (x 1 y))']) {
      const messages = await warnings(`${half}\n${use}`)
      expect(messages, half).toHaveLength(1)
      expect(messages[0], half).toMatch(/is never closed|Malformed struct/)
    }
  })

  test('a pattern that is still being typed', async () => {
    for (const half of ['[(con', '[(cons h', '[(cons h)', '[(cons h . t) h])']) {
      const messages = await warnings(`(match null ${half}`)
      expect(messages, half).not.toContainEqual(expect.stringContaining('never matches'))
    }
  })

  test('half a struct in an imported file', async () => {
    expect(await warnings('(import "half.scm")\n(match 1 [(point x y) x] [_ 0])', {
      'half.scm': '(struct point (x',
    })).toEqual([expect.stringContaining("The file 'half.scm' has an error")])
  })
})
