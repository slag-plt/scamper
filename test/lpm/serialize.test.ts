import { describe, expect, test } from 'vitest'
import * as L from '../../src/lpm'
import { compile } from '../../src/scheme'

// The serialized form of an LPM program (docs/lpm-format.md, #489).

const r = L.rangeOf(1, 2, 1, 1, 9, 8)

/** @returns `prog` written and read back. */
const roundTrip = (prog: L.Prog): L.Prog => L.deserializeProg(L.serializeProg(prog))

/** @returns the value a one-literal program holds after a round trip. */
function litRoundTrip(v: L.Value): L.Value {
  const [s] = roundTrip([L.mkStmtExp([L.mkLit(v, r)], r)])
  if (s.tag !== 'stmtexp' || s.expr[0].tag !== 'lit') { throw new Error('expected a literal') }
  return s.expr[0].value
}

async function compiled(src: string): Promise<L.Prog> {
  const { prog, diagnostics } = await compile(src)
  expect(diagnostics).toEqual([])
  if (prog === undefined) { throw new Error('expected a program') }
  return prog
}

/** @returns every op, statement and pattern tag in `prog`. */
function tagsOf(prog: L.Prog): Set<string> {
  const tags = new Set<string>()
  const pat = (p: L.Pat): void => {
    tags.add(p.tag)
    if (p.tag === 'pctor' || p.tag === 'pvec') { p.args.forEach(pat) }
  }
  const blk = (b: L.Blk): void => {
    for (const op of b) {
      tags.add(op.tag)
      if (op.tag === 'cls') { blk(op.body) }
      if (op.tag === 'if') { blk(op.thenB); blk(op.elseB) }
      if (op.tag === 'let') { op.bindings.forEach((x) => { pat(x.pat); blk(x.value) }); blk(op.body) }
      if (op.tag === 'match') { op.branches.forEach(([p, b]) => { pat(p); blk(b) }) }
    }
  }
  for (const s of prog) {
    tags.add(s.tag)
    if ('expr' in s) { blk(s.expr) }
  }
  return tags
}

describe('a program survives a round trip', () => {
  // Every core form, each derived form's provenance, and every pattern.
  const src = `
(import image)
(import music m)
(struct point (x y))
(define f (lambda (x & rest) (if (and x #t) (or #f x) (cond [#f 1] [else 2]))))
(define g #(+ %1 1))
(define v [1 2 3])
(define o { "a" 1 })
(define h (lambda (p) (match p [(point x _) x] [[a b] a] [null 0] ["s" 1] [y y])))
(define k (let ([a 1] [b 2]) (begin a b)))
(define q (lambda () ??))
(display (with-handler (lambda (e) 0) (lambda () (apply + (list 1 2)))))
(define-export z 1)
(+ 1 2)
`
  test('every form, compared field by field', async () => {
    const prog = await compiled(src)
    expect(roundTrip(prog)).toEqual(prog)
  })

  test('the program uses every op, statement and pattern but the four below', async () => {
    expect([...tagsOf(await compiled(src))].sort()).toEqual([
      'ap', 'cls', 'define', 'disp', 'export', 'hole', 'if', 'import', 'let', 'lit',
      'match', 'pctor', 'plit', 'pop-scope', 'pvar', 'pvec', 'pwild', 'var',
    ])
  })

  // A student's top-level expression is a disp; only a library has stmtexp.
  test('stmtexp, ap-spread and the handler ops, which only the library emits', () => {
    // Resolved, as a program is once loaded: a round trip resolves what it reads.
    const prog: L.Prog = L.resolveProg([L.mkStmtExp([
      L.mkVar('f', r), L.mkVar('args', r), L.mkApSpread(r), L.mkPushHandler(r), L.mkPopHandler(r),
    ], r)])
    expect(roundTrip(prog)).toEqual(prog)
  })

  test('a revived range is plain data equal to the original', async () => {
    const [s] = roundTrip(await compiled('(+ 1 2)'))
    expect(s.range).toEqual(L.rangeOf(1, 1, 0, 1, 7, 6))
    expect(L.rangeToString(s.range)).toBe('1:1-1:7')
  })

  test('noRange revives as a range isNoRange accepts', () => {
    const [s] = roundTrip([L.mkStmtExp([L.mkLit(1)])])
    expect(L.isNoRange(s.range)).toBe(true)
  })
})

describe('literal values', () => {
  test.for([
    ['a number', 3.5], ['a boolean', false], ['a string', 'hi'], ['the empty list', null],
    ['Infinity, which JSON writes as null', Infinity], ['-Infinity', -Infinity], ['NaN', NaN],
    ['void', undefined], ['a vector holding void', [1, undefined, 'x']],
    ['a char', L.mkChar('a')], ['a struct field list', ['x', 'y']],
    ['a pair holding void', L.mkPair(undefined, 2)], ['a list', L.mkList(1, 2, 3)],
    ['a struct', L.mkStruct('point', ['x', 'y'], [1, 2])],
    ['a contract spec', { params: ['number?', { or: ['string?', { listOf: 'number?' }] }], restParam: 'any?' }],
  ] as [string, L.Value][])('%s', ([, v]) => {
    expect(litRoundTrip(v)).toEqual(v)
  })

  test('-0 keeps its sign', () => {
    expect(Object.is(litRoundTrip(-0), -0)).toBe(true)
  })

  test('a pattern literal is written the same way', () => {
    const prog: L.Prog = [L.mkStmtExp([L.mkMatch([[L.mkPLit(-Infinity, r), [L.mkLit(1, r)]]], r)], r)]
    expect(roundTrip(prog)).toEqual(prog)
  })
})

describe('what is refused', () => {
  const lit = (v: L.Value): L.Prog => [L.mkStmtExp([L.mkLit(v, r)], r)]

  test.for([
    ['a native function', (x: number) => x],
    ['a closure', L.mkClosure(['x'], [], undefined, () => undefined)],
    ['a host object', new Map()],
  ] as [string, L.Value][])('writing %s as a literal', ([, v]) => {
    expect(() => L.serializeProg(lit(v))).toThrow(L.ICE)
  })

  test('writing a running let, whose cursor has moved', () => {
    const op = L.mkLet([{ pat: L.mkPVar('a', r), value: [L.mkLit(1, r)] }], [L.mkVar('a', r)], r, 1)
    expect(() => L.serializeProg([L.mkStmtExp([op], r)])).toThrow('a running let cannot be written')
  })

  test.for([
    ['another version', '{"lpm":0,"prog":[]}', 'expected LPM format version 1, found 0'],
    ['no version', '{"prog":[]}', 'found nothing'],
    ['an unknown op', '{"lpm":1,"prog":[{"tag":"stmtexp","range":[1,1,0,1,1,0],"expr":[{"tag":"jump","range":[1,1,0,1,1,0]}]}]}', 'unknown op "jump"'],
    ['an unknown statement', '{"lpm":1,"prog":[{"tag":"loop","range":[1,1,0,1,1,0]}]}', 'unknown statement "loop"'],
    ['a missing field', '{"lpm":1,"prog":[{"tag":"define","range":[1,1,0,1,1,0],"expr":[]}]}', 'expected field "name"'],
    ['a short range', '{"lpm":1,"prog":[{"tag":"disp","range":[1,1,0],"expr":[]}]}', 'expected a range of six numbers'],
    ['text that is not JSON', 'lpm 1', 'not JSON'],
  ])('reading %s', ([, text, msg]) => {
    expect(() => L.deserializeProg(text)).toThrow(msg)
  })
})

test('the encoding is pinned', async () => {
  // A change here is a change to the format: raise LPM_FORMAT_VERSION and
  // update docs/lpm-format.md, then this text.
  expect(L.serializeProg(await compiled('(define f (lambda (x) x))'))).toBe(
    '{"lpm":1,"prog":[{"tag":"define","name":"f","expr":[{"tag":"cls","params":["x"],"name":"##anonymous##","body":[{"tag":"var","name":"x","range":[1,23,22,1,23,22]}],"range":[1,11,10,1,24,23]}],"range":[1,1,0,1,25,24]}]}',
  )
})
