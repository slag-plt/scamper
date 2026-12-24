import { describe, expect, test } from 'vitest'
import { reductionTrace } from '../harness.js'

// Regression for #866: a trace drew a name that a lambda, `let` or `match`
// binds as the value of a top-level variable of the same name. raise.ts took
// the names a form binds out of the local scopes only, so looking one up went
// on to find the top level.

/** @returns the trace of `src` where the top level has `x` as 10. */
async function traceWithX(src: string): Promise<string[]> {
  const [x, ...steps] = await reductionTrace(`(define x 10)\n${src}`)
  expect(x).toBe('10')
  return steps
}

describe('a trace draws a bound name as itself (#866)', () => {
  test('a parameter', async () => {
    expect(await traceWithX('((lambda (x) (+ x 1)) 1)')).toEqual([
      '((lambda (x) (+ x 1)) 1)',
      '(+ 1 1)',
      '2',
    ])
  })

  test('a rest parameter', async () => {
    expect(await traceWithX('((lambda (y & x) (cons y x)) 1 2)')).toEqual([
      '((lambda (y & x) (cons y x)) 1 2)',
      '(cons 1 (list 2))',
      '(list 1 2)',
    ])
  })

  test('the parameter of an outer lambda', async () => {
    expect(
      await traceWithX('((lambda (x) (lambda (y) (+ x y))) 1)'),
    ).toEqual([
      '((lambda (x) (lambda (y) (+ x y))) 1)',
      '(lambda (y) (+ 1 y))',
    ])
  })

  test('a let binding, until it has its value', async () => {
    expect(
      await traceWithX('(let ([y (+ 1 1)] [x (+ y 1)]) (+ x y))'),
    ).toEqual([
      '(let ([y (+ 1 1)] [x (+ y 1)]) (+ x y))',
      '(let ([y 2] [x (+ y 1)]) (+ x y))',
      '(let ([x (+ 2 1)]) (+ x 2))',
      '(let ([x 3]) (+ x 2))',
      '(+ 3 2)',
      '5',
    ])
  })

  test('a later let binding, in the lambda that an earlier one is', async () => {
    expect(
      await traceWithX('(let ([y (if #t (lambda (w) x) 0)] [x 1]) (y 0))'),
    ).toEqual([
      '(let ([y (if #t (lambda (w) x) 0)] [x 1]) (y 0))',
      '(let ([y (lambda (w) x)] [x 1]) (y 0))',
      '(let ([x 1]) (y 0))',
      '(y 0)',
      '1',
    ])
  })

  test('a name in a pattern, in its own branch only', async () => {
    expect(
      await traceWithX('(match (+ 1 2) [[x _] (+ x 1)] [_ (+ x 2)])'),
    ).toEqual([
      '(match (+ 1 2) [[x _] (+ x 1)] [_ (+ 10 2)])',
      '(match 3 [[x _] (+ x 1)] [_ (+ 10 2)])',
      '(+ 10 2)',
      '12',
    ])
  })

  test('in the steps of a library call that unfolds', async () => {
    expect(await traceWithX('(map (lambda (x) (+ x 1)) (list 1 2))')).toEqual([
      '(map (lambda (x) (+ x 1)) (list 1 2))',
      '(list ((lambda (x) (+ x 1)) 1) ((lambda (x) (+ x 1)) 2))',
      '(list (+ 1 1) ((lambda (x) (+ x 1)) 2))',
      '(list 2 ((lambda (x) (+ x 1)) 2))',
      '(list 2 (+ 2 1))',
      '(list 2 3)',
    ])
  })

  test('a parameter with the name of a library constant', async () => {
    expect(await reductionTrace('((lambda (pi) (+ pi 1)) 1)')).toEqual([
      '((lambda (pi) (+ pi 1)) 1)',
      '(+ 1 1)',
      '2',
    ])
  })
})

// What followed a `let` or `match` was drawn with the names that it had bound,
// since raise.ts ignored the op that ends a scope.
describe('a name keeps its own meaning after a form that binds it (#866)', () => {
  test('after a let', async () => {
    expect(await traceWithX('(+ (let ([x 1]) (* x 2)) x)')).toEqual([
      '(+ (let ([x 1]) (* x 2)) 10)',
      '(+ (* 1 2) 10)',
      '(+ 2 10)',
      '12',
    ])
  })

  test('after a let whose bindings take steps', async () => {
    expect(
      await traceWithX('(+ (let ([x (+ 1 1)] [y 3]) (* x y)) x)'),
    ).toEqual([
      '(+ (let ([x (+ 1 1)] [y 3]) (* x y)) 10)',
      '(+ (let ([x 2] [y 3]) (* x y)) 10)',
      '(+ (let ([y 3]) (* 2 y)) 10)',
      '(+ (* 2 3) 10)',
      '(+ 6 10)',
      '16',
    ])
  })

  test('after a match, in a function', async () => {
    const f = '(lambda (n) (+ (match n [(cons n t) (* n 1)]) (length n)))'
    expect(await reductionTrace(`(define f ${f})\n(f (list 5))`)).toEqual([
      f,
      '(f (list 5))',
      '(+ (match (list 5) [(cons n t) (* n 1)]) (length (list 5)))',
      '(+ (* 5 1) (length (list 5)))',
      '(+ 5 (length (list 5)))',
      '(+ 5 1)',
      '6',
    ])
  })

  test('after a match that has yet to find its branch', async () => {
    expect(
      await traceWithX('(+ (match 3 [(cons x _) x] [x (* x 2)]) x)'),
    ).toEqual([
      '(+ (match 3 [(cons x _) x] [x (* x 2)]) 10)',
      '(+ (* 3 2) 10)',
      '(+ 6 10)',
      '16',
    ])
  })

  test('after one form inside another, and between two', async () => {
    expect(
      await traceWithX('(+ (let ([x 1]) (+ (let ([x 2]) (* x 3)) x)) x)'),
    ).toEqual([
      '(+ (let ([x 1]) (+ (let ([x 2]) (* x 3)) x)) 10)',
      '(+ (+ (let ([x 2]) (* x 3)) 1) 10)',
      '(+ (+ (* 2 3) 1) 10)',
      '(+ (+ 6 1) 10)',
      '(+ 7 10)',
      '17',
    ])
    expect(
      await traceWithX('(+ (let ([x 1]) (* x 2)) (let ([y x]) (* y 1)))'),
    ).toEqual([
      '(+ (let ([x 1]) (* x 2)) (let ([y 10]) (* y 1)))',
      '(+ (* 1 2) (let ([y 10]) (* y 1)))',
      '(+ 2 (let ([y 10]) (* y 1)))',
      '(+ 2 (* 10 1))',
      '(+ 2 10)',
      '12',
    ])
  })
})

describe('a trace still draws a top-level variable as its value', () => {
  test('where nothing binds its name', async () => {
    expect(await traceWithX('((lambda (y) (+ x y)) 1)')).toEqual([
      '((lambda (y) (+ 10 y)) 1)',
      '(+ 10 1)',
      '11',
    ])
  })

  test('in a function from outside the form that binds its name', async () => {
    expect(
      await traceWithX(
        '(define fs (list (lambda (y) (+ x y))))\n((lambda (x) (cons 0 fs)) 1)',
      ),
    ).toEqual([
      '(list (lambda (y) (+ 10 y)))',
      '((lambda (x) (cons 0 (list (lambda (y) (+ 10 y))))) 1)',
      '(cons 0 (list (lambda (y) (+ 10 y))))',
      '(list 0 (lambda (y) (+ 10 y)))',
    ])
  })
})
