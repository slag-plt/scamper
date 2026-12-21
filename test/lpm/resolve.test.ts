import { describe, expect, test } from 'vitest'
import { readFileSync } from 'fs'
import { resolve as resolvePath } from 'path'
import * as L from '../../src/lpm'
import * as S from '../../src/scheme'
import { Fiber } from '../../src/lpm/fiber'
import { stepFiberWith } from '../util.js'

// Locals are resolved to slots when a program is loaded (#792): codegen and
// deserializeProg write each `var` op's `depth` and `index` (resolve.ts).

async function compiled(src: string): Promise<L.Prog> {
  const { prog, diagnostics } = await S.compile(src)
  expect(diagnostics).toEqual([])
  if (prog === undefined) throw new Error('expected a program')
  return prog
}

/** Every `var` op in `prog`, in order, as `name@depth:index`. */
function slotsOf(prog: L.Prog): string[] {
  const out: string[] = []
  const blk = (b: L.Blk): void => {
    for (const op of b) {
      switch (op.tag) {
        case 'var': out.push(`${op.name}@${String(op.depth)}:${String(op.index)}`); break
        case 'cls': blk(op.body); break
        case 'if': blk(op.thenB); blk(op.elseB); break
        case 'let': op.bindings.forEach((b) => { blk(b.value) }); blk(op.body); break
        case 'match': op.branches.forEach(([, b]) => { blk(b) }); break
        default: break
      }
    }
  }
  for (const s of prog) if ('expr' in s) blk(s.expr)
  return out
}

describe('where a variable is found', () => {
  test('a parameter, a captured one, and a free name', async () => {
    expect(slotsOf(await compiled('(lambda (x y) (lambda (z) (+ x z)))'))).toEqual([
      '+@-1:-1', 'x@1:0', 'z@0:0',
    ])
  })

  test("a let's binders share one scope, its values inside it (letrec)", async () => {
    expect(slotsOf(await compiled('(lambda (n) (let ([a n] [b a]) (+ a b n)))'))).toEqual([
      'n@1:0', 'a@0:0', '+@-1:-1', 'a@0:0', 'b@0:1', 'n@1:0',
    ])
  })

  test("a match branch's variables, nested patterns in order", async () => {
    // A branch binding nothing still makes a scope, so `v` is one further out.
    expect(slotsOf(await compiled(
      '(lambda (v) (match v [(pair a (pair b c)) (list c b a)] [_ v]))',
    ))).toEqual(['v@0:0', 'list@-1:-1', 'c@0:2', 'b@0:1', 'a@0:0', 'v@1:0'])
  })

  test('an inner binder shadows an outer one', async () => {
    expect(slotsOf(await compiled('(lambda (x) (let ([x (+ x 1)]) x))'))).toEqual([
      '+@-1:-1', 'x@0:0', 'x@0:0',
    ])
  })

  test('a name bound twice in one scope means its last binding', async () => {
    expect(slotsOf(await compiled('(lambda (x x) x)'))).toEqual(['x@0:1'])
  })

  test('a rest parameter is the last slot', async () => {
    expect(slotsOf(await compiled('(lambda (a & more) (list a more))'))).toEqual([
      'list@-1:-1', 'a@0:0', 'more@0:1',
    ])
  })

  test('a qualified name is never local', async () => {
    expect(slotsOf(await compiled('(import image i) (lambda (i) i.rgb)'))).toEqual(['i.rgb@-1:-1'])
  })
})

describe('when it is resolved', () => {
  test('a program read back from the serialized form is resolved too', async () => {
    const prog = await compiled('(lambda (x) (let ([y x]) y))')
    expect(slotsOf(L.deserializeProg(L.serializeProg(prog)))).toEqual(slotsOf(prog))
  })

  test('a hand-built op is left unresolved, and runs by name', () => {
    const fiber = new Fiber([L.mkDisp([L.mkVar('x')])], L.Env.empty.extendWithTopLevel(['x', 7]))
    stepFiberWith(fiber)
    expect(fiber.lastResult).toBe(7)
  })

  test('an op reachable from two scopes is an internal error', () => {
    const shared = [L.mkVar('x')]
    expect(() => L.resolveProg([L.mkDisp([
      L.mkCls(['x'], shared),
      L.mkCls(['y', 'x'], shared),
    ])])).toThrow(L.ICE)
  })
})

// The scoping corners the samples may not reach, run alongside them.
const CORNERS = `
(define f (lambda (a & rest) (let ([b (+ a 1)]) (match rest [null b] [(cons _ _) (let ([c b]) (+ a c))]))))
(f 1)
(f 1 2)
(define g (lambda (x x) (match x [_ (let ([y x]) (match y [0 x] [_ (+ x y)]))])))
(g 1 2)
(define h (lambda (n) (let ([k n]) (match k [0 (lambda () k)] [_ (let ([j (- k 1)]) (lambda () (+ k ((h j)))))]))))
((h 3))
(let ([x 1] [x 2]) x)
`

// The property everything above serves: a slot holds what a search by name
// would have found, and a name left free is bound by no local scope. Checked
// at every variable reference of real programs -- including all the standard
// library code they run.
test.for([
  ['samples/showcase.scm', 100],
  ['samples/libs.scm', 100],
  ['scoping corners', 10],
] as const)('every resolved reference in %s reads what a search by name finds', async ([file, atLeast]) => {
  const src = file.endsWith('.scm')
    ? readFileSync(resolvePath(__dirname, '../..', file), 'utf8')
    : CORNERS
  const fiber = new Fiber(await compiled(src), S.mkInitialEnv())
  let locals = 0
  const wrong: string[] = []
  const check = (f: Fiber): void => {
    const frame = f.frames.at(-1)
    const op = frame?.remainingOps().at(-1)
    if (frame === undefined || op?.tag !== 'var' || op.depth === undefined) return
    if (op.depth < 0) {
      if (frame.env.isLocal(op.name)) wrong.push(`${op.name} is local, but resolved free`)
      return
    }
    const byName = frame.env.lookup(op.name)
    if (!byName.found || byName.slot !== frame.env.localAt(op.depth, op.index ?? -1, op.name)) {
      wrong.push(`${op.name}@${String(op.depth)}:${String(op.index)}`)
    }
    locals++
  }
  try {
    stepFiberWith(fiber, check)
  } catch (e) {
    // A sample may end in an error on purpose; what ran is what is checked.
    if (!(e instanceof L.ScamperError)) throw e
  }
  expect(wrong).toEqual([])
  expect(locals).toBeGreaterThan(atLeast)
})

test("a slot whose name is not the op's is an internal error", () => {
  const env = L.Env.empty.extendWithLocals(['x', 1])
  expect(env.localAt(0, 0, 'x')).toBe(1)
  expect(() => env.localAt(0, 0, 'y')).toThrow(L.ICE)
})
