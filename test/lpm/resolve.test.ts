import { describe, expect, test } from 'vitest'
import { readFileSync } from 'fs'
import { resolve as resolvePath } from 'path'
import * as L from '../../src/lpm'
import * as S from '../../src/scheme'
import { Fiber } from '../../src/lpm/fiber'
import { stepFiberWith } from '../util.js'
import { runProgram } from '../harness.js'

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

/**
 * Steps `src`, checking the property everything here serves at each variable
 * reference it makes, the standard library's included: a slot holds what a
 * search by name would have found, and a name left free is bound by no local
 * scope.
 * @returns how many local references were checked, and each one that was wrong
 */
async function checkSlots(src: string): Promise<{ locals: number; wrong: string[] }> {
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
    // A program may end in an error on purpose; what ran is what is checked.
    if (!(e instanceof L.ScamperError)) throw e
  }
  return { locals, wrong }
}

test.for([
  ['samples/showcase.scm', 100],
  ['samples/libs.scm', 100],
  ['scoping corners', 10],
] as const)('every resolved reference in %s reads what a search by name finds', async ([file, atLeast]) => {
  const src = file.endsWith('.scm')
    ? readFileSync(resolvePath(__dirname, '../..', file), 'utf8')
    : CORNERS
  const { locals, wrong } = await checkSlots(src)
  expect(wrong).toEqual([])
  expect(locals).toBeGreaterThan(atLeast)
})

/**
 * Pins where each reference in `src` resolves, as `name@depth:index` in order,
 * then runs it: its output must be `out`, the same as main's, and every slot it
 * reads must hold what a search by name finds.
 */
async function expectCorner(src: string, slots: string[], out: string[]): Promise<void> {
  expect(slotsOf(await compiled(src))).toEqual(slots)
  expect(await runProgram(src)).toEqual(out)
  const { locals, wrong } = await checkSlots(src)
  expect(wrong).toEqual([])
  expect(locals).toBeGreaterThan(0)
}

// Lexical addresses at their corners. Two references can share an address and
// still mean different bindings -- the parameter `x` and a branch's own `x` are
// both 0:0 -- so each program is run as well as resolved.
describe('locals at various indices', () => {
  test('each of six parameters at its own index', async () => {
    await expectCorner(
      '(define six (lambda (a b c d e f) (list f e d c b a)))\n(six 1 2 3 4 5 6)',
      ['list@-1:-1', 'f@0:5', 'e@0:4', 'd@0:3', 'c@0:2', 'b@0:1', 'a@0:0', 'six@-1:-1'],
      ['(list 6 5 4 3 2 1)'],
    )
  })

  test("each of a let's five binders at its own index", async () => {
    await expectCorner(
      '(let ([p 1] [q 2] [r 3] [s 4] [t 5]) (list t s r q p))',
      ['list@-1:-1', 't@0:4', 's@0:3', 'r@0:2', 'q@0:1', 'p@0:0'],
      ['(list 5 4 3 2 1)'],
    )
  })

  test("a nested pattern's variables in the order they are written", async () => {
    await expectCorner(
      '(match (pair (pair 1 2) (pair 3 4)) [(pair (pair w x) (pair y z)) (list z y x w)])',
      ['pair@-1:-1', 'pair@-1:-1', 'pair@-1:-1', 'list@-1:-1', 'z@0:3', 'y@0:2', 'x@0:1', 'w@0:0'],
      ['(list 4 3 2 1)'],
    )
  })

  test('a rest parameter after three others', async () => {
    await expectCorner(
      '(define f (lambda (a b c & more) (list more c b a)))\n(f 1 2 3 4 5)',
      ['list@-1:-1', 'more@0:3', 'c@0:2', 'b@0:1', 'a@0:0', 'f@-1:-1'],
      ['(list (list 4 5) 3 2 1)'],
    )
  })

  test('a name bound twice is at its last index', async () => {
    await expectCorner(
      '(define f (lambda (x y x) (list x y)))\n(f 1 2 3)',
      ['list@-1:-1', 'x@0:2', 'y@0:1', 'f@-1:-1'],
      ['(list 3 2)'],
    )
  })

  test("a name an inner scope rebinds is at the inner scope's index", async () => {
    await expectCorner(
      '(define f (lambda (a b c) (let ([z 0] [c 9]) (list c b a z))))\n(f 1 2 3)',
      ['list@-1:-1', 'c@0:1', 'b@1:1', 'a@1:0', 'z@0:0', 'f@-1:-1'],
      ['(list 9 2 1 0)'],
    )
  })
})

describe('nested scopes from let and match', () => {
  test('five scopes deep, each read at its own depth', async () => {
    await expectCorner(
      `(define f
        (lambda (a0 a1)
          (let ([b0 (+ a0 10)] [b1 (+ a1 10)])
            (match (list b0 b1)
              [(cons c0 (cons c1 null))
               (let ([d0 (* c0 100)])
                 (match (pair d0 c1)
                   [(pair e0 e1) (list a0 a1 b0 b1 c0 c1 d0 e0 e1)]))]))))
      (f 1 2)`,
      [
        '+@-1:-1', 'a0@1:0', '+@-1:-1', 'a1@1:1', 'list@-1:-1', 'b0@0:0', 'b1@0:1',
        '*@-1:-1', 'c0@1:0', 'pair@-1:-1', 'd0@0:0', 'c1@1:1',
        'list@-1:-1', 'a0@4:0', 'a1@4:1', 'b0@3:0', 'b1@3:1', 'c0@2:0', 'c1@2:1', 'd0@1:0', 'e0@0:0', 'e1@0:1',
        'f@-1:-1',
      ],
      ['(list 1 2 11 12 11 12 1100 1100 12)'],
    )
  })

  test("a let's later values read its earlier binders, in its own scope", async () => {
    await expectCorner(
      '(let ([a 1] [b (+ a 1)] [c (* b 10)]) (list a b c))',
      ['+@-1:-1', 'a@0:0', '*@-1:-1', 'b@0:1', 'list@-1:-1', 'a@0:0', 'b@0:1', 'c@0:2'],
      ['(list 1 2 20)'],
    )
  })

  test("a let binder read before it is assigned is the let's, not found yet", async () => {
    await expectCorner(
      '(let ([p q] [q 1]) p)',
      ['q@0:1', 'p@0:0'],
      ['Runtime error [1:10-1:10]: Variable "q" is referenced before it is defined'],
    )
  })

  test("a match's scrutinee is read outside the scope its branch makes", async () => {
    // Both are x@0:0: the parameter, then the branch's own x, one higher.
    await expectCorner(
      '(define f (lambda (x) (match (+ x 1) [x (list x)])))\n(f 1)',
      ['+@-1:-1', 'x@0:0', 'list@-1:-1', 'x@0:0', 'f@-1:-1'],
      ['(list 2)'],
    )
  })

  test('a branch that fails to match makes no scope, and the next makes its own', async () => {
    await expectCorner(
      '(define f (lambda (v) (match v [(pair a 0) (list "first" a)] [(pair a b) (list "second" a b)])))\n(f (pair 1 2))',
      ['v@0:0', 'list@-1:-1', 'a@0:0', 'list@-1:-1', 'a@0:0', 'b@0:1', 'f@-1:-1', 'pair@-1:-1'],
      ['(list "second" 1 2)'],
    )
  })

  test("a match inside a let's value is inside the let's scope", async () => {
    await expectCorner(
      '(let ([m (match (pair 1 2) [(pair p q) (+ p q)])] [n 10]) (list m n))',
      ['pair@-1:-1', '+@-1:-1', 'p@0:0', 'q@0:1', 'list@-1:-1', 'm@0:0', 'n@0:1'],
      ['(list 3 10)'],
    )
  })
})

describe('walking out of nested scopes', () => {
  test('after a let or a match ends, a name means what it did before', async () => {
    await expectCorner(
      '(define f (lambda (x) (list (let ([x 2]) x) x (match 3 [x x]) x)))\n(f 1)',
      ['list@-1:-1', 'x@0:0', 'x@0:0', 'x@0:0', 'x@0:0', 'f@-1:-1'],
      ['(list 2 1 3 1)'],
    )
  })

  test('a name whose scope has ended is not found', async () => {
    await expectCorner(
      '(define f (lambda (x) (list (let ([y 1]) y) y)))\n(f 1)',
      ['list@-1:-1', 'y@0:0', 'y@-1:-1', 'f@-1:-1'],
      ['Runtime error [1:45-1:45]: Variable not found: y'],
    )
  })

  test('a tail call from inside a let and a match leaves both behind', async () => {
    await expectCorner(
      '(define loop (lambda (n acc) (let ([m (- n 1)]) (match n [0 acc] [_ (loop m (+ acc n))]))))\n(loop 10 0)',
      [
        '-@-1:-1', 'n@1:0', 'n@1:0', 'acc@2:1',
        'loop@-1:-1', 'm@1:0', '+@-1:-1', 'acc@2:1', 'n@2:0', 'loop@-1:-1',
      ],
      ['55'],
    )
  })

  test('an error raised in nested scopes unwinds to its handler, and what follows reads its own', async () => {
    await expectCorner(
      `(define f
        (lambda (a)
          (let ([b (* a 10)])
            (list
              (with-handler (lambda (msg) (list "caught" msg b))
                            (lambda () (let ([c 1]) (match c [d (error "deep")]))))
              a b))))
      (f 1)`,
      [
        '*@-1:-1', 'a@1:0', 'list@-1:-1', 'with-handler@-1:-1',
        'list@-1:-1', 'msg@0:0', 'b@1:0', 'c@0:0', 'error@-1:-1',
        'a@1:0', 'b@0:0', 'f@-1:-1',
      ],
      ['(list (list "caught" "deep" 10) 1 10)'],
    )
  })

  test('a popped scope cannot be read', () => {
    const inner = L.Env.empty.extendWithLocals(['x', 1]).pushScope([['y', 2]])
    expect(inner.localAt(0, 0, 'y')).toBe(2)
    expect(inner.localAt(1, 0, 'x')).toBe(1)
    const popped = inner.popScope()
    expect(popped.localAt(0, 0, 'x')).toBe(1)
    // Where y was is x's scope now, and past x's is nothing.
    expect(() => popped.localAt(0, 0, 'y')).toThrow(L.ICE)
    expect(() => popped.localAt(1, 0, 'x')).toThrow(L.ICE)
  })

  test('a resolved reference run without its scopes is an internal error, not a wrong value', async () => {
    // `x` resolves to 1:0, the parameter one scope out from the let's.
    const [stmt] = await compiled('(lambda (x) (let ([y 1]) x))')
    const cls = 'expr' in stmt ? stmt.expr[0] : undefined
    const letOp = cls?.tag === 'cls' ? cls.body[0] : undefined
    if (letOp?.tag !== 'let') throw new Error('expected a let')
    expect(slotsOf([L.mkDisp(letOp.body)])).toEqual(['x@1:0'])
    const runIn = (env: L.Env) => () => { stepFiberWith(new Fiber([L.mkDisp(letOp.body)], env)) }
    // One scope too few, and a scope that does not bind x where x should be.
    expect(runIn(S.mkInitialEnv().extendWithLocals(['x', 1]))).toThrow(L.ICE)
    expect(runIn(S.mkInitialEnv().extendWithLocals(['z', 1]).pushScope([['y', 2]]))).toThrow(L.ICE)
    // Under the scopes it was resolved for, it reads the parameter.
    const fiber = new Fiber([L.mkDisp(letOp.body)], S.mkInitialEnv().extendWithLocals(['x', 7]).pushScope([['y', 2]]))
    stepFiberWith(fiber)
    expect(fiber.lastResult).toBe(7)
  })
})

describe('nested functions', () => {
  test('each enclosing function and scope at its own depth', async () => {
    await expectCorner(
      '(define f (lambda (a) (lambda (b) (let ([c (+ a b)]) (lambda (d) (match d [e (list a b c d e)]))))))\n(((f 1) 2) 3)',
      [
        '+@-1:-1', 'a@2:0', 'b@1:0', 'd@0:0',
        'list@-1:-1', 'a@4:0', 'b@3:0', 'c@2:0', 'd@1:0', 'e@0:0', 'f@-1:-1',
      ],
      ['(list 1 2 3 3 3)'],
    )
  })

  test("a closure reads the scopes it was made in, not its caller's", async () => {
    // `use` binds x and y itself, deeper, and the closure still reads its own.
    await expectCorner(
      `(define make (lambda (x) (let ([y (* x 2)]) (lambda (z) (list x y z)))))
      (define use (lambda (g) (let ([x 100] [y 200]) (match 300 [z (g z)]))))
      (use (make 1))`,
      [
        '*@-1:-1', 'x@1:0', 'list@-1:-1', 'x@2:0', 'y@1:0', 'z@0:0',
        'g@2:0', 'z@0:0', 'use@-1:-1', 'make@-1:-1',
      ],
      ['(list 1 2 300)'],
    )
  })

  test('a closure called by library code reads its own scopes', async () => {
    await expectCorner(
      '(define f (lambda (n) (let ([k (* n 10)]) (map (lambda (x) (+ x k n)) (list 1 2 3)))))\n(f 2)',
      [
        '*@-1:-1', 'n@1:0', 'map@-1:-1', '+@-1:-1', 'x@0:0', 'k@1:0', 'n@2:0',
        'list@-1:-1', 'f@-1:-1',
      ],
      ['(list 23 24 25)'],
    )
  })

  test("a let's closures call each other through its scope", async () => {
    await expectCorner(
      `(let ([ev? (lambda (n) (if (zero? n) #t (od? (- n 1))))]
            [od? (lambda (n) (if (zero? n) #f (ev? (- n 1))))])
        (list (ev? 10) (od? 7)))`,
      [
        'zero?@-1:-1', 'n@0:0', 'od?@1:1', '-@-1:-1', 'n@0:0',
        'zero?@-1:-1', 'n@0:0', 'ev?@1:0', '-@-1:-1', 'n@0:0',
        'list@-1:-1', 'ev?@0:0', 'od?@0:1',
      ],
      ['(list #t #t)'],
    )
  })

  test('each recursive call reads its own scope at the same address', async () => {
    await expectCorner(
      '(define f (lambda (n) (let ([m n]) (if (zero? m) null (cons m (f (- m 1)))))))\n(f 3)',
      [
        'n@1:0', 'zero?@-1:-1', 'm@0:0', 'cons@-1:-1', 'm@0:0',
        'f@-1:-1', '-@-1:-1', 'm@0:0', 'f@-1:-1',
      ],
      ['(list 3 2 1)'],
    )
  })
})

test("a slot whose name is not the op's is an internal error", () => {
  const env = L.Env.empty.extendWithLocals(['x', 1])
  expect(env.localAt(0, 0, 'x')).toBe(1)
  expect(() => env.localAt(0, 0, 'y')).toThrow(L.ICE)
})
