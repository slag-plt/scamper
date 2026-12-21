import { describe, expect, test } from 'vitest'
import { runProgram, runProgramTraced } from '../harness.js'

// The runtime reads its frames back as source: a reduction trace, step mode
// and an error's range all come from them (src/scheme/raise.ts). #792 changes
// how a frame holds its ops and its locals -- cursors into the program's own
// blocks, slots resolved when a program is loaded -- and none of that may show.
// So every form whose read-back depends on a frame's state -- a `let` part-way
// through its bindings, a `match` past a failed branch, a closure over a `let`,
// a handler unwinding a frame -- is pinned here, its trace and its output,
// errors and their ranges included. The snapshots were recorded before #792.

const programs: Record<string, string> = {
  'let-progress': `
(define f (lambda (n) (let ([a (+ n 1)] [b (* n 2)] [c (- n 3)]) (+ a b c))))
(f 5)
(let ([x 1]) (let ([y (+ x 1)]) (let ([x (* y 10)]) (+ x y))))
`,
  'letrec': `
(define g (lambda (n)
  (let ([even? (lambda (k) (if (zero? k) #t (odd? (- k 1))))]
        [odd? (lambda (k) (if (zero? k) #f (even? (- k 1))))])
    (even? n))))
(g 4)
(let ([h (lambda () z)] [z 3]) (h))
(let ([w w]) w)
`,
  'match': `
(define sum (lambda (l) (match l [null 0] [(cons x rest) (+ x (sum rest))])))
(sum (list 1 2 3))
(define classify (lambda (v) (match v [(pair a (pair b c)) (list a b c)] [[p q] (+ p q)] [0 "zero"] [_ "other"])))
(classify (pair 1 (pair 2 3)))
(classify (vector 4 5))
(classify 0)
(classify "s")
(match 7 [1 "one"])
(define dup (lambda (v) (match v [(pair x x) x])))
(dup (pair 1 2))
`,
  'closures': `
(define make-adder (lambda (n) (lambda (x) (+ x n))))
(define add5 (make-adder 5))
(add5 10)
(map (lambda (x) (* x x)) (list 1 2 3))
(define compose (lambda (f g) (lambda (x) (f (g x)))))
((compose add5 (make-adder 1)) 0)
(let ([k 3]) (map (lambda (x) (+ x k)) (list 1 2)))
(filter (lambda (x) (> x 1)) (list 1 2 3))
(fold-left (lambda (acc x) (+ acc x)) 0 (list 1 2 3))
`,
  'errors': `
(define f (lambda (x) (+ x undefined-thing)))
(f 1)
(let ([p (cons 1 null)]) (let ([(pair a b) p]) a))
(if 3 1 2)
(cond [5 1] [else 2])
(and 1 #t)
((lambda (x y) x) 1)
(define bad (lambda (n) (if (zero? n) (car null) (bad (- n 1)))))
(bad 3)
(vector-ref (vector 1 2) 5)
(map (lambda (x) (+ x "a")) (list 1))
(??)
`,
  'handlers': `
(with-handler (lambda (e) (string-append "caught: " e)) (lambda () (let ([x 1]) (error "boom"))))
(define safe-div (lambda (a b) (with-handler (lambda (e) 0) (lambda () (if (zero? b) (error "div") (/ a b))))))
(+ (safe-div 1 0) (safe-div 6 3))
(with-handler (lambda (e) e) (lambda () (with-handler (lambda (e2) (error (string-append "re-" e2))) (lambda () (error "inner")))))
`,
  'rest-opt': `
(define f (lambda (x & rest) (list x rest)))
(f 1)
(f 1 2 3)
(apply + (list 1 2 3))
(range 5)
(range 1 10 3)
(string-split "a,b" ",")
(define g (lambda (a a) a))
(g 1 2)
`,
  'toplevel': `
(define later (lambda () (+ defined-after 1)))
(define defined-after 41)
(later)
(define car 5)
(list (car (list 9)) car)
(define x 10)
(define f (lambda (x) (+ x 1)))
(f 1)
(map (lambda (x) (+ x 1)) (list x))
(struct point (px py))
(define p (point 1 2))
(match p [(point a b) (+ a b)])
(point-px p)
`,
  'derived': `
(define f (lambda (n) (cond [(< n 0) "neg"] [(= n 0) "zero"] [else (and (> n 1) (or #f "big"))])))
(f -1)
(f 0)
(f 5)
(begin (+ 1 1) 2)
(map #(* %1 2) (list 1 2))
[1 (+ 1 1) 3]
{ "a" (+ 1 2) }
(let ([a 1]) (let ([b (+ a 1)]) (* a b)))
`,
  // A call in tail position of its own block, under a frame that still has
  // work to do: only the innermost block is finished, so it is no tail call.
  'a call under pending work': `
(define f (lambda (x) x))
(+ 1 (if #t (let ([a 1]) (f a)) 0))
(define g (lambda (n) (+ 1 (match n [0 0] [_ (let ([m (- n 1)]) (g m))]))))
(g 3)
`,
}

describe.each(Object.entries(programs))('%s', (_, src) => {
  test('its output and errors', async () => {
    expect(await runProgram(src)).toMatchSnapshot()
  })
  test('its reduction trace', async () => {
    expect(await runProgramTraced(src)).toMatchSnapshot()
  })
})
