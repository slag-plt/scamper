import { describe, expect, test } from 'vitest'
import { ICE } from '../../../src/lpm'
import * as A from '../../../src/scheme/ast'
import { buildAstTree } from '../../../src/scheme/ast-tree'
import { expandProgram } from '../../../src/scheme/expansion'
import { shapeEnvFor } from '../../../src/scheme/function-shape'
import { parser } from '../../../src/scheme/generated/parser'
import { compile, tokenizeAndParse } from '../../../src/scheme'
import { lowerProgram } from '../../../src/scheme/codegen'
import { scopeCheckProgram } from '../../../src/scheme/scope'
import { makeScopeTreeFromProgram } from '../../../src/scheme/scope-tree'
import { parse } from './test-utils'

// What is left of a program that does not parse (#804).

/** `v` without what the shape of a program does not depend on. */
function bare(v: unknown): unknown {
  if (Array.isArray(v)) return v.map(bare)
  if (typeof v !== 'object' || v === null) return v
  return Object.fromEntries(
    Object.entries(v)
      .filter(([k, x]) => k !== 'range' && k !== 'docComments' && x !== undefined)
      .map(([k, x]) => [k, bare(x)]),
  )
}

/** The program that `src` is read as, and what is reported about it. */
function partial(src: string) {
  const { prog, errors } = parse(src)
  expect(errors, `errors for ${src}`).not.toEqual([])
  return { prog: bare(prog), messages: errors.map((e) => e.message) }
}

const id = (name: string) => A.mkId(name)
const num = (n: number) => A.mkLit(n)
const missing = A.mkUnknown('', [])
const app = (head: string, ...args: A.Exp[]) => A.mkApp(id(head), args)

/** Checks that the expression `src` is read as `exp`. */
const expectExp = (src: string, exp: A.Exp) => {
  expect(partial(src).prog, src).toEqual(bare([A.mkStmtExp(exp)]))
}

describe('a form keeps the parts that parse', () => {
  test('a definition keeps its name', () => {
    expect(partial('(define f)').prog).toEqual(bare([A.mkDefine(id('f'), missing)]))
    expect(partial('(define-export f)').prog).toEqual(
      bare([A.mkDefineExport(id('f'), missing)]),
    )
    expect(partial('(define f 1 2)').prog).toEqual(
      bare([A.mkDefine(id('f'), num(1))]),
    )
    expect(partial('(struct p)').prog).toEqual(bare([A.mkStruct(id('p'), [])]))
    expect(partial('(struct p (x 5 y))').prog).toEqual(
      bare([A.mkStruct(id('p'), [id('x'), id('y')])]),
    )
  })

  test('a function keeps its parameters', () => {
    expectExp('(lambda (x y))', A.mkLam([id('x'), id('y')], missing))
    expectExp('(lambda (x & ) x)', A.mkLam([id('x')], id('x')))
    expectExp('(lambda (x) a b)', A.mkLam([id('x')], id('a')))
  })

  test('a binding form keeps its bindings', () => {
    expectExp(
      '(let ([x 1] [y]) (+ x y))',
      A.mkLet(
        [
          { pat: id('x'), value: num(1) },
          { pat: id('y'), value: missing },
        ],
        app('+', id('x'), id('y')),
      ),
    )
    expectExp('(let ([x 1]))', A.mkLet([{ pat: id('x'), value: num(1) }], missing))
    expectExp(
      '(match x [(pair a b)])',
      A.mkMatch(id('x'), [
        { pat: A.mkPCtor(id('pair'), [id('a'), id('b')]), body: missing },
      ]),
    )
  })

  test('something missing is an unknown with no text', () => {
    expectExp('(if a b)', A.mkIf(id('a'), id('b'), missing))
    expectExp('(cond [a] [else])', A.mkCond([{ test: id('a'), body: missing }], undefined, missing))
    expectExp('(begin)', A.mkBegin([missing]))
    expectExp('{"a" 1 "b"}', A.mkObj([
      { key: A.mkLit('a'), value: num(1) },
      { key: A.mkLit('b'), value: missing },
    ]))
    expect(partial('(display)').prog).toEqual(bare([A.mkDisp(missing)]))
  })

  test('something that cannot be read is an unknown with its text', () => {
    expectExp('(+ 1 . 2)', app('+', num(1), A.mkUnknown('.', []), num(2)))
    expectExp("(f 'x)", app('f', A.mkUnknown("'", []), id('x')))
    expectExp('(f #\\foo)', app('f', A.mkUnknown('#\\foo', [])))
    expectExp('(f %1)', app('f', A.mkUnknown('%1', [])))
  })

  test('a statement with no name to keep is an unknown with its parts', () => {
    expectExp(
      '(define a.b (f x))',
      A.mkUnknown('(define a.b (f x))', [app('f', id('x'))]),
    )
    expectExp('(define)', A.mkUnknown('(define)', []))
    expectExp('(import foo.scm)', A.mkUnknown('(import foo.scm)', []))
  })
})

describe('a mistake is kept to the definition it is in', () => {
  const after = '\n\n;;; (g n) -> number?\n(define g 5)'

  test.each([
    '(define f (lambda (n) (* n n))',
    '(define f (lambda (n) (* n (+ n 1',
    '(define f (lambda (n) (* n n))))',
    '(define f "hello)',
    '(define f (if (zero? 1',
    '(define',
    '(',
  ])('%s', (src) => {
    const { prog, errors } = parse(src + after)
    expect(errors.length).toBeGreaterThan(0)
    const last = prog.at(-1) as A.Define
    expect(last).toMatchObject({ tag: 'define', name: { name: 'g' } })
    expect(last.docComments?.map((c) => c.line)).toEqual([
      ';;; (g n) -> number?',
    ])
    expect(last.range.begin.idx).toBe(src.length + after.lastIndexOf('('))
  })

  test('an unfinished form does not take the next statement for a part of it', () => {
    // Lezer skips the bracket that closes each of these, on its own.
    for (const src of ['(let', '(match', '(cond', '(lambda', '(define f (let (']) {
      const { prog } = parse(src + after)
      expect(prog.at(-1), src).toMatchObject({ tag: 'define', name: { name: 'g' } })
    }
  })

  test('what is left over from a form is not a statement of its own', () => {
    const { prog } = partial('(define f (lambda (x) (g x) (define y 1)))')
    expect(prog).toEqual(
      bare([
        A.mkDefine(id('f'), A.mkLam([id('x')], app('g', id('x')))),
        A.mkStmtExp(A.mkUnknown('(define y 1)', [id('y'), num(1)])),
      ]),
    )
  })
})

describe('what is reported', () => {
  test.each([
    ['(define f (lambda (n) (* n n))', ['This "(" is never closed.']],
    ['(f 1))', ['This ")" does not close anything.']],
    ['(f "a)', ['This string is never closed.', 'This "(" is never closed.']],
    ['(lambda (x) a b)', ['A lambda needs a list of parameters and a body, but this one has 2 bodies. Put them in a begin.']],
    // Once, for the lambda that has two bodies, and not for the define around it.
    // Nor for a form that is known to be unfinished.
    ['(define f (if 1', ['This "(" is never closed: 2 closing brackets are missing.']],
    [
      '(define f (lambda (x) (f x) (g x)))',
      ['A lambda needs a list of parameters and a body, but this one has 2 bodies. Put them in a begin.'],
    ],
  ])('%s', (src, messages) => {
    expect(partial(src).messages.sort()).toEqual(messages.sort())
  })

  test('in the order they are in the source', () => {
    const { errors } = parse('(define f (if 1 2))\n(define g (h 3)\n(define i (if 4 5))')
    expect(errors.map((e) => e.range?.begin.line)).toEqual([1, 2, 3])
  })
})

// Every form in the language, balanced and valid.
const EVERY_FORM = `(import image img)
(import "a.scm")
; a comment
(struct point (x y))
;;; (f n) -> number?
;;;   n: number?
(define f
  (lambda (n & rest)
    (let ([m (+ n 1)] [[a _] [1 2]])
      (if (and #t (or #f (zero? m))) "a \\"b\\"" #\\a))))
;;; (g x) -> any
(define-export g #(f % %2 [%1 ??] {"k" null}))
(export f)
(display (cond [(f 1) 1.5] [else (img.circle 5)]))
(match (point 1 2)
  [(point x 3) (begin x x)]
  ["s" 1]
  [_ (g)])
`

describe('no damage to a program is too much', () => {
  /** Whether the grammar has no place for some part of `src`. */
  function isMalformed(src: string): boolean {
    let found = false
    parser.parse(src).iterate({
      enter: ({ type }) => {
        found ||= type.isError
      },
    })
    return found
  }

  /** Checks what holds of the program `src` is read as, however broken it is. */
  function check(src: string): A.Prog {
    const { prog, errors: found } = parse(src)
    if (isMalformed(src)) {
      expect(found, `errors for ${src}`).not.toEqual([])
      expect(tokenizeAndParse(src).program).toBeUndefined()
    }
    for (const { range } of found) {
      expect(range?.begin.idx).toBeGreaterThanOrEqual(0)
      expect(range?.end.idx).toBeLessThan(Math.max(1, src.length))
    }
    // None of these know that anything is wrong.
    expandProgram(prog)
    buildAstTree(prog, src)
    shapeEnvFor(prog)
    if (found.length === 0) {
      expect(JSON.stringify(prog)).not.toContain('"tag":"unknown"')
    }
    return prog
  }

  const offsets = Array.from(EVERY_FORM, (_, i) => i)

  test('the program is a valid one to begin with', () => {
    expect(parse(EVERY_FORM).errors).toEqual([])
  })

  test('cut off at any point', () => {
    for (const i of offsets) check(EVERY_FORM.slice(0, i))
  })

  test('with any character missing', () => {
    for (const i of offsets) {
      const prog = check(EVERY_FORM.slice(0, i) + EVERY_FORM.slice(i + 1))
      // What is defined elsewhere is still defined.
      const names = prog.flatMap((s) =>
        s.tag === 'define' || s.tag === 'defexport' ? [s.name.name] : [],
      )
      for (const [name, start, next] of [
        ['f', '(define f', ';;; (g'],
        ['g', ';;; (g', '(export'],
      ]) {
        const isInside =
          EVERY_FORM.indexOf(start) - 1 <= i && i <= EVERY_FORM.indexOf(next)
        if (!isInside) expect(names, `without character ${String(i)}`).toContain(name)
      }
    }
  })

  test('nor for checking what names mean', async () => {
    // Fewer of these, for how much longer each takes.
    for (const i of offsets.filter((i) => i % 7 === 0)) {
      const { prog, errors } = parse(EVERY_FORM.slice(0, i) + EVERY_FORM.slice(i + 1))
      await scopeCheckProgram(errors, expandProgram(prog))
      await makeScopeTreeFromProgram(prog)
    }
  })

  test('but one with an unknown in it is never compiled', async () => {
    expect((await compile('(+ 1 . 2)')).prog).toBeUndefined()
    const unknown = parse('(+ 1 . 2)').prog
    expect(() => lowerProgram(unknown)).toThrow(ICE)
  })

  test.each(['(', ')', ']', '"', ' 5 ', ' . ', ' x ', ' if '])(
    'with %j too many anywhere',
    (extra) => {
      for (const i of offsets) {
        check(EVERY_FORM.slice(0, i) + extra + EVERY_FORM.slice(i))
      }
    },
  )
})
