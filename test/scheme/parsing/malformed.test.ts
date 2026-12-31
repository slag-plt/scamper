import { describe, expect, test } from 'vitest'
import type { ScamperDiagnostic } from '../../../src/scheme/diagnostic'
import { parseProgramFromSource } from '../../../src/scheme/lezer-bridge'

function messages(src: string): string[] {
  const found: ScamperDiagnostic[] = []
  parseProgramFromSource(found, src)
  return found.map((d) => d.message)
}

const IF = 'An if needs a guard, an if-branch and an else-branch, but this one'
const DEFINE = 'A define needs a name and a value, but this one'
const FUNCTION = 'A define needs a name first. To define a function, write (define f (lambda (x) ...)).'
const LAMBDA = 'A lambda needs a list of parameters and a body, but this one'
const PARAMETERS = 'The parameters of a lambda go in parentheses, as in (lambda (x) ...).'
const LET = 'A let needs a list of bindings and a body, but this one'
const BINDINGS = 'The bindings of a let go in brackets, as in (let ([x 1]) ...).'
const BINDING = 'A binding of a let needs a name and a value, as in (let ([x 1]) ...).'
const STRUCT = 'A struct needs a name and a list of fields, as in (struct point (x y)).'
const IMPORT = 'An import needs one library or one file, as in (import image) or (import "shapes.scm").'
const INNER_DEFINE = "A define can't be inside another form. Use a let there, as in (let ([x 1]) ...)."

describe('a form with the wrong parts says what is wrong', () => {
  test.each([
    ['(if #t 1)', `${IF} has no else-branch.`],
    ['(if #t)', `${IF} has no if-branch and no else-branch.`],
    ['(if)', `${IF} is empty.`],
    ['(if #t 1 2 3)', `${IF} has 4 parts.`],
    ['(define x)', `${DEFINE} has no value.`],
    ['(define x 1 2)', `${DEFINE} has 2 values.`],
    ['(define (f x) x)', FUNCTION],
    ['(define-export x)', 'A define-export needs a name and a value, but this one has no value.'],
    ['(lambda (x))', `${LAMBDA} has no body.`],
    ['(lambda (x) (f x) x)', `${LAMBDA} has 2 bodies. Put them in a begin.`],
    ['(lambda x x)', PARAMETERS],
    ['(lambda [x] x)', PARAMETERS],
    ['(let ([x 1]))', `${LET} has no body.`],
    ['(let ([x 1]) x x x)', `${LET} has 3 bodies. Put them in a begin.`],
    ['(let (x 1) x)', BINDINGS],
    ['(let ((x 1)) x)', BINDINGS],
    ['(let [x 1] x)', BINDINGS],
    ['(let ([x]) x)', BINDING],
    ['(cond [#t])', 'A branch of a cond needs a test and a value, as in [test value].'],
    ['(cond (#t 1))', 'The branches of a cond go in brackets, as in [test value].'],
    ['(match 1 [_])', 'A branch of a match needs a pattern and a value, as in [pattern value].'],
    ['(match 1 (_ 2))', 'The branches of a match go in brackets, as in [pattern value].'],
    ['(match)', 'A match needs a value and a list of branches, but this one is empty.'],
    ['(begin)', 'A begin needs at least one expression, but this one is empty.'],
    ['(display)', 'A display needs a value, but this one is empty.'],
    ['(display 1 2)', 'A display needs a value, but this one has 2 values.'],
    ['(struct point)', STRUCT],
    ['(struct point x y)', STRUCT],
    ['(import)', IMPORT],
    ['(import "a.scm" "b.scm")', IMPORT],
  ])('%s', (src, message) => {
    expect(messages(src)).toEqual([message])
  })
})

describe('the parts are counted', () => {
  test('past brackets in strings, characters and comments', () => {
    expect(messages('(if (f "a) b") ; not (these\n  [#\\a 1])')).toEqual([`${IF} has no else-branch.`])
  })

  test('of each form, also within another', () => {
    expect(messages('(display (if #t 1 2 3) 4)')).toEqual([
      'A display needs a value, but this one has 2 values.',
      `${IF} has 4 parts.`,
    ])
    expect(messages('(define f #(if % 1))')).toEqual([`${IF} has no else-branch.`])
  })

  test('also if the program has a bracket missing somewhere else', () => {
    expect(messages('(display (+ 1 2)\n(define x)\n(if #t 1)')).toEqual([
      'This "(" is never closed.',
      `${DEFINE} has no value.`,
      `${IF} has no else-branch.`,
    ])
  })
})

// Reading the rest of the file again for each of them took eight seconds.
test('a file full of them does not take long', () => {
  const found = messages('(if #t (+ 1 2) ; a note\n)\n'.repeat(1000))
  expect(found).toHaveLength(1000)
  expect(new Set(found)).toEqual(new Set([`${IF} has no else-branch.`]))
}, 4000)

describe('a statement inside another form', () => {
  test('is said to be one, and a begin is no advice for it', () => {
    expect(messages('(lambda (x) (define y 1) (+ x y))')).toEqual([
      `${LAMBDA} has 2 bodies.`,
      INNER_DEFINE,
    ])
    expect(messages('(if #t (display 1) 2)')).toEqual(["A display can't be inside another form."])
  })
})

// Where the count is right, or the source has something that is no token at all.
test.each([
  '(define 5 1)',
  '(define else #f)',
  '(if else 1 2)',
  '(if #t . 1)',
  '(lambda (x 1) x)',
  '(cond [else 1] [#t 2])',
  '(let loop ([x 1]) x)',
  '(export 1)',
  '(+ 1 if)',
])('%s has the same message as before', (src) => {
  expect(messages(src)).toEqual([expect.stringMatching(/^Malformed /)])
})

test('every form that a message shows is one that parses', () => {
  const shown = [FUNCTION, PARAMETERS, BINDINGS, STRUCT, INNER_DEFINE]
    .map((m) => /\(.*\)/.exec(m)?.[0].replace('...', '1') ?? '')
  shown.push(...(IMPORT.match(/\(import [^)]*\)/g) ?? []))
  expect(shown).toHaveLength(7)
  for (const form of [...shown, '(cond [#t 1])', '(match 1 [_ 2])', '(lambda (x) (begin (f x) x))']) {
    expect(messages(form), form).toEqual([])
  }
})
