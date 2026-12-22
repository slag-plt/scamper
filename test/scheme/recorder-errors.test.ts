import { expect, test } from 'vitest'
import { mkLoc, mkRange, ScamperError } from '../../src/lpm'
import Scamper, { initialize } from '../../src/scamper'
import { compile, compileRecording } from '../../src/scheme'

// Being recorded must not change how a program fails: not the message, nor
// where it points, nor which procedure it names. Contract checks once moved
// errors by wrapping calls in calls (#239, #254), so this holds every kind of
// error against the same program run without a recorder.

await initialize()

/** What a student is told about each error. */
const told = (errors: readonly ScamperError[] | 'timeout') =>
  errors === 'timeout'
    ? errors
    : errors.map((e) => ({
        message: e.message,
        begin: e.range?.begin.idx,
        end: e.range?.end.idx,
        source: e.source,
        file: e.modName,
      }))

const run = async (prog: Parameters<Scamper['runAside']>[0]) =>
  told(await Scamper.getInstance().runAside(prog, 1000).done)

/** The body of `(define f (lambda (x) ...))`, run as `(f 1)`; and highlights. */
const failing: [body: string, highlights: string[]][] = [
  // Library functions, called with the wrong thing
  ['(car x)', ['(car x)', 'define f']],
  ['(string-length x)', ['(string-length x)', 'x)']],
  ['(+ 1 (vector-ref (vector 1) x))', ['(vector-ref', '(vector 1)', '(+ 1']],
  ['(map car (list x))', ['(map', '(list x)', 'car (']],
  ['(map (lambda (y) (car y)) (list x))', ['(car y)', '(lambda (y)', '(map']],
  ['(error "boom")', ['(error', '"boom"']],
  ['(p-a x)', ['(p-a x)']],
  // Calls that cannot be made
  ['(x 2)', ['(x 2)', '2)']],
  ['(two x)', ['(two x)']],
  ['(let ([h (lambda (a b) a)]) (h x))', ['(lambda (a b)', '(h x)', '(let']],
  ['(let ([h #(+ %1 %2)]) (h x))', ['#(+', '(h x)']],
  ['(apply (lambda (a b) a) (list x))', ['(apply', '(lambda (a b)']],
  // Forms, including the ones that expand into others
  ['(if x 1 2)', ['(if', 'x 1']],
  ['(and #t x)', ['(and', 'x)']],
  ['(or #f x)', ['(or', '#f']],
  ['(cond [(= x 2) 3])', ['(cond', '(= x 2)']],
  ['(cond [x 3])', ['(cond', 'x 3']],
  ['(match x [2 3])', ['(match', 'x [']],
  ['(let ([(pair a b) x]) a)', ['(let', 'x])']],
  ['(let ([a b] [b x]) a)', ['(let', 'b] [']],
  ['(begin x nope)', ['(begin', 'nope']],
  ['[x (car x)]', ['[x', '(car x)']],
  ['{"a" (car x)}', ['{"a"', '"a"', '(car x)']],
  ['{x 1}', ['{x', 'x 1']],
  ['(#(car %) x)', ['(#(', '#(', '(car %)', '%)']],
  ['(+ x ??)', ['(+ x', '??']],
  // Errors raised while handling another
  [
    '(with-handler (lambda (e) (car e)) (lambda () (car x)))',
    ['(with-handler', '(car e)', '(car x)', '(lambda (e)', '(lambda ()'],
  ],
  // Too many nested calls
  ['(deep x)', ['(deep x)', 'x)']],
]

const fileWith = (body: string) => `(struct p (a))
(define two (lambda (a b) a))
(define deep (lambda (n) (+ 1 (deep n))))
;;; (f x) -> any
;;;   x : any
;;; Fails.
;;; @example (f 1) -> 0
(define f (lambda (x) ${body}))`

test.each(failing.flatMap(([body, hs]) => hs.map((h) => [body, h])))(
  '%s fails the same way with %s recorded',
  async (body, highlight) => {
    const src = fileWith(body)
    const { prog } = await compile(`${src}\n(f 1)`)
    const at = src.lastIndexOf(highlight)
    const range = mkRange(mkLoc(1, 1, at), mkLoc(1, 1, at + highlight.length - 1))
    const { recording } = compileRecording(src, range)
    if (prog === undefined || recording === undefined) {
      throw new Error('did not compile')
    }
    const plain = await run(prog)
    expect(plain).toHaveLength(1)
    expect(await run(recording.prog)).toEqual(plain)
    expect(recording.recorder.rows()).not.toEqual([])
  },
)
