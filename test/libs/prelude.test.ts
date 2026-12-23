import { afterEach, beforeEach, describe, expect, test } from 'vitest'
import { runProgram } from './harness.js'
import { getFS, localBackend, setBackend, type t as FS } from '../../src/fs'
import { MockFileSystem } from '../stubs/mock-file-system'

/** getFS throws when no file system is installed; this reports that as undefined. */
function tryGetFS(): FS | undefined {
  try {
    return getFS()
  } catch {
    return undefined
  }
}

////////////////////////////////////////////////////////////////////////////////

// add1/sub1 and their aliases increment/decrement (#572). The composition cases
// are the point of the request: they are wanted for talking about composing
// functions, which a procedure is needed for and an operator is not.
test('add1-sub1', async () => {
  expect(
    await runProgram(`
(add1 1)
(add1 -5)
(add1 0)
(add1 2.5)
(sub1 1)
(sub1 -5)
(sub1 0)
(sub1 2.5)
(increment 1)
(increment -5)
(decrement 1)
(decrement -5)
((compose add1 add1) 1)
((compose sub1 add1) 7)
(map add1 (list 1 2 3))
(map decrement (list 1 2 3))
`),
  ).toEqual([
    '2',
    '-4',
    '1',
    '3.5',
    '0',
    '-6',
    '-1',
    '1.5',
    '2',
    '-4',
    '0',
    '-6',
    '3',
    '7',
    '(list 2 3 4)',
    '(list 0 1 2)',
  ])
})

test('add1-sub1 reject a non-number', async () => {
  // Each is defined in its own right rather than aliased, so each carries its
  // own contract and turns a non-number away itself.
  for (const name of ['add1', 'sub1', 'increment', 'decrement']) {
    expect(await runProgram(`(${name} "a")`)).toEqual([
      `Runtime error: (${name}) expected a number as the first argument, received string`,
    ])
  }
})

test('abs-quotient', async () => {
  expect(
    await runProgram(`
(abs 13)
(abs 0.71)
(abs 111)
(abs 4)
(abs 6.1)
(abs -5)
(abs -0.69)
(abs 89)
(abs 0)
(abs -0.10000000000000009)
(quotient 7 2)
(quotient 100 1)
(quotient 2 2)
`),
  ).toEqual([
    '13',
    '0.71',
    '111',
    '4',
    '6.1',
    '5',
    '0.69',
    '89',
    '0',
    '0.10000000000000009',
    '3',
    '100',
    '1',
  ])
})

test('append-reverse', async () => {
  expect(
    await runProgram(`
(append (list "ab" "ba") (list 1 2 3) (list))
(append (list) (list))
(append (list "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld")
 (list "Hello" "World"))
(append (list #t #t #t #t) (list #f #f #f #f) (list "a" "a"))
(append (list 10 10 10 10 10) (list #t #t) (list "abab" "abab"))
(reverse (list "ab" "ba"))
(reverse (list))
(reverse (list "Hello" "World"))
(reverse (list "abab" "abab"))
(reverse (list 1 2 3))
(reverse (list 1 2 3 4 5))
(reverse (reverse (list 1 2 3 4 5 6 7 8 9 10)))
`),
  ).toEqual([
    '(list "ab" "ba" 1 2 3)',
    'null',
    '(list "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "Hello" "World")',
    '(list #t #t #t #t #f #f #f #f "a" "a")',
    '(list 10 10 10 10 10 #t #t "abab" "abab")',
    '(list "ba" "ab")',
    'null',
    '(list "World" "Hello")',
    '(list "abab" "abab")',
    '(list 3 2 1)',
    '(list 5 4 3 2 1)',
    '(list 1 2 3 4 5 6 7 8 9 10)',
  ])
})

// TODO: skipped because L.callScamperFn now always throws "Javascript
// library functions can no longer call Scamper functions" - map's own
// implementation calls the user-supplied function argument via
// callScamperFn regardless of whether it's a JsFunction or a closure. Only
// the `apply` calls in this test pass; `map` needs to be rewritten in
// Scamper itself (like all-satisfy? in prelude.scm) before this can pass.
test('apply-map', async () => {
  expect(
    await runProgram(`
(apply string-length (list "HelloWorld"))
(apply list (list "HelloWorld" "HelloWorld" "HelloWorld"))
(apply string-split (list "HelloWorld" "l"))
(apply + (list 1 2 3 4 5 6 7 8 9 10))
(apply * (list 9 5 10))
(map string-length (list "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld"))
(map procedure? (list string-length list + -) )
(map car (list (pair 2 4) (pair "a" "b") (pair "first" "second")))
(map cdr (list (pair 2 4) (pair "a" "b") (pair "first" "second")))
`),
  ).toEqual([
    '10',
    '(list "HelloWorld" "HelloWorld" "HelloWorld")',
    '(list "He" "" "oWor" "d")',
    '55',
    '450',
    '(list 10 10 10 10 10 10 10 10 10 10)',
    '(list #t #t #t #t)',
    '(list 2 "a" "first")',
    '(list 4 "b" "second")',
  ])
})

test('apply', async () => {
  expect(
    await runProgram(`
(apply (lambda (x) (+ x 1)) (list 1))

(apply + (list 3 4))

(apply min (list 3 1 8 9 2 -5 0 3 5 1))
`),
  ).toEqual(['2', '7', '-5'])
})

test('arithmetic', async () => {
  expect(
    await runProgram(`
(+ 1 2 3 4 5)
(- 22 7 2 1 8)
(* 1 2 3 4 5)
(/ 22 2 5 4)
(+ 5)
(- 5)
(* 5)
(/ 5)
`),
  ).toEqual(['15', '4', '120', '0.55', '5', '-5', '5', '0.2'])
})

test('asin-acos-atan', async () => {
  expect(
    await runProgram(`
(asin 0.4201670368266409)
(asin 0.6518337710215366)
(asin -0.8645514486106083)
(asin -0.7568024953079282)
(asin -0.18216250427209588)
(asin 0.9589242746631385)
(asin -0.6365371822219679)
(asin 0.8600694058124532)
(asin 0)
(acos 0.9074467814501962)
(acos 0.7583618759905082)
(acos -0.5025443191453852)
(acos -0.6536436208636119)
(acos 0.9832684384425845)
(acos 0.28366218546322625)
(acos 0.7712460149971067)
(acos 0.5101770449416689)
(acos 1)
(atan 0.4630211329364896)
(atan 0.8595286652169407)
(atan 1.7203486651303583)
(atan 1.1578212823495777)
(atan -0.18526223068913525)
(atan 3.380515006246586)
(atan -0.8253361052690248)
(atan 1.6858253705060158)
(atan 0)
`),
  ).toEqual([
    '0.43362938564082704',
    '0.71',
    '-1.0442571243572367',
    '-0.8584073464102067',
    '-0.1831853071795868',
    '1.2831853071795865',
    '-0.69',
    '1.0354056994857892',
    '0',
    '0.4336293856408271',
    '0.71',
    '2.0973355292325566',
    '2.2831853071795867',
    '0.18318530717958706',
    '1.2831853071795865',
    '0.69',
    '1.0354056994857892',
    '0',
    '0.43362938564082704',
    '0.71',
    '1.0442571243572367',
    '0.8584073464102068',
    '-0.1831853071795868',
    '1.2831853071795865',
    '-0.69',
    '1.0354056994857894',
    '0',
  ])
})

test('assoc', async () => {
  expect(
    await runProgram(`
(define inventory (list (pair "apples" 5) (pair "bananas" 2) (pair "oranges" 8)))

inventory

(assoc-key? "apples" inventory)

(assoc-key? "grapes" inventory)

(assoc-ref "apples" inventory)

(assoc-ref "bananas" inventory)

(assoc-ref "oranges" inventory)

(define updated-inventory (assoc-set "apples" 3 inventory))

updated-inventory

(assoc-ref "apples" updated-inventory)

(assoc-ref "bananas" updated-inventory)

(assoc-ref "oranges" updated-inventory)

`),
  ).toEqual([
    '(list (pair "apples" 5) (pair "bananas" 2) (pair "oranges" 8))',
    '#t',
    '#f',
    '5',
    '2',
    '8',
    '(list (pair "apples" 3) (pair "bananas" 2) (pair "oranges" 8))',
    '3',
    '2',
    '8',
  ])
})

test('car-cdr', async () => {
  expect(
    await runProgram(`
(car (pair #t #f))
(car (pair 1 2))
(car (pair "hi" "bye"))
(car (pair "a" "b"))
(car (pair 0.003 100))
(cdr (pair 1 2))
(cdr (pair #t #f))
(cdr (pair "hi" "bye"))
(cdr (pair "a" "b"))
(cdr (pair 0.003 100))

`),
  ).toEqual([
    '#t',
    '1',
    '"hi"',
    '"a"',
    '0.003',
    '2',
    '#f',
    '"bye"',
    '"b"',
    '100',
  ])
})

describe('list accessors (c[ad]+r family)', () => {
  function mkAccessorTestSource(list: string, fn: string): string {
    return `
      (define test-list ${list})
      (${fn} test-list)
    `
  }

  test('car', async () => {
    expect(await runProgram(mkAccessorTestSource('(list "a" "b" "c")', 'car'))).toEqual(
      ['"a"'],
    )
  })

  test('cdr', async () => {
    expect(await runProgram(mkAccessorTestSource('(list "a" "b" "c")', 'cdr'))).toEqual(
      ['(list "b" "c")'],
    )
  })

  // 4-character accessor tests
  test('caar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource('(list (list "a" "b") (list "c" "d"))', 'caar'),
      ),
    ).toEqual(['"a"'])
  })

  test('cadr', async () => {
    expect(
      await runProgram(mkAccessorTestSource('(list "a" "b" "c")', 'cadr')),
    ).toEqual(['"b"'])
  })

  test('cdar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource('(list (list "a" "b") (list "c" "d"))', 'cdar'),
      ),
    ).toEqual(['(list "b")'])
  })

  test('cddr', async () => {
    expect(
      await runProgram(mkAccessorTestSource('(list "a" "b" "c")', 'cddr')),
    ).toEqual(['(list "c")'])
  })

  // 5-character accessor tests
  test('caaar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list (list "a" "b") (list "c" "d")) (list (list "e" "f") (list "g" "h")))',
          'caaar',
        ),
      ),
    ).toEqual(['"a"'])
  })

  test('cadar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list "a" (list "b" "c")) (list "d" (list "e" "f")))',
          'cadar',
        ),
      ),
    ).toEqual(['(list "b" "c")'])
  })

  test('cdaar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list (list "a" "b") (list "c" "d")) (list (list "e" "f") (list "g" "h")))',
          'cdaar',
        ),
      ),
    ).toEqual(['(list "b")'])
  })

  test('cddar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list "a" "b" "c") (list "d" "e" "f"))',
          'cddar',
        ),
      ),
    ).toEqual(['(list "c")'])
  })

  test('caadr', async () => {
    expect(
      await runProgram(mkAccessorTestSource('(list "a" (list "b" "c") "d")', 'caadr')),
    ).toEqual(['"b"'])
  })

  test('caddr', async () => {
    expect(
      await runProgram(mkAccessorTestSource('(list "a" "b" "c" "d")', 'caddr')),
    ).toEqual(['"c"'])
  })

  test('cdadr', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource('(list "a" (list "b" "c" "d") "e")', 'cdadr'),
      ),
    ).toEqual(['(list "c" "d")'])
  })

  test('cdddr', async () => {
    expect(
      await runProgram(mkAccessorTestSource('(list "a" "b" "c" "d")', 'cdddr')),
    ).toEqual(['(list "d")'])
  })

  // 6-character accessor tests
  test('caaaar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list (list (list "a" "b") (list "c" "d")) (list (list "e" "f") (list "g" "h"))) (list (list (list "i" "j") (list "k" "l")) (list (list "m" "n") (list "o" "p"))))',
          'caaaar',
        ),
      ),
    ).toEqual(['"a"'])
  })

  test('cadaar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list (list "a" (list "b" "c")) (list "d" (list "e" "f"))) (list (list "g" (list "h" "i")) (list "j" (list "k" "l"))))',
          'cadaar',
        ),
      ),
    ).toEqual(['(list "b" "c")'])
  })

  test('cdaaar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list (list (list "a" "b") (list "c" "d")) (list (list "e" "f") (list "g" "h"))) (list (list (list "i" "j") (list "k" "l")) (list (list "m" "n") (list "o" "p"))))',
          'cdaaar',
        ),
      ),
    ).toEqual(['(list "b")'])
  })

  test('cddaar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list (list "a" "b" "c") (list "d" "e" "f")) (list (list "g" "h" "i") (list "j" "k" "l")))',
          'cddaar',
        ),
      ),
    ).toEqual(['(list "c")'])
  })

  test('caadar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list "a" (list (list "b" "c") (list "d" "e"))) (list "f" (list (list "g" "h") (list "i" "j"))))',
          'caadar',
        ),
      ),
    ).toEqual(['(list "b" "c")'])
  })

  test('caddar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list "a" "b" (list "c" "d")) (list "e" "f" (list "g" "h")))',
          'caddar',
        ),
      ),
    ).toEqual(['(list "c" "d")'])
  })

  test('cdadar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list "a" (list (list "b" "c") (list "d" "e"))) (list "f" (list (list "g" "h") (list "i" "j"))))',
          'cdadar',
        ),
      ),
    ).toEqual(['(list (list "d" "e"))'])
  })

  test('cdddar', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list (list "a" "b" "c" "d") (list "e" "f" "g" "h"))',
          'cdddar',
        ),
      ),
    ).toEqual(['(list "d")'])
  })

  test('caaadr', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list "a" (list (list "b" "c") (list "d" "e")) "f")',
          'caaadr',
        ),
      ),
    ).toEqual(['"b"'])
  })

  test('cadadr', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list "a" (list "b" (list "c" "d")) "e")',
          'cadadr',
        ),
      ),
    ).toEqual(['(list "c" "d")'])
  })

  test('cdaadr', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource(
          '(list "a" (list (list "b" "c") (list "d" "e")) "f")',
          'cdaadr',
        ),
      ),
    ).toEqual(['(list "c")'])
  })

  test('cddadr', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource('(list "a" (list "b" "c" "d") "e")', 'cddadr'),
      ),
    ).toEqual(['(list "d")'])
  })

  test('caaddr', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource('(list "a" "b" (list "c" "d") "e")', 'caaddr'),
      ),
    ).toEqual(['"c"'])
  })

  test('cadddr', async () => {
    expect(
      await runProgram(mkAccessorTestSource('(list "a" "b" "c" "d" "e")', 'cadddr')),
    ).toEqual(['"d"'])
  })

  test('cdaddr', async () => {
    expect(
      await runProgram(
        mkAccessorTestSource('(list "a" "b" (list "c" "d" "e") "f")', 'cdaddr'),
      ),
    ).toEqual(['(list "d" "e")'])
  })

  test('cddddr', async () => {
    expect(
      await runProgram(mkAccessorTestSource('(list "a" "b" "c" "d" "e")', 'cddddr')),
    ).toEqual(['(list "e")'])
  })
})

test('ceiling', async () => {
  expect(
    await runProgram(`
(ceiling 3.2)
(ceiling 4)
(ceiling 3.001)
(ceiling -2.1)
(ceiling 0.0)
`),
  ).toEqual(['4', '4', '4', '-2', '0'])
})

test('char-comp', async () => {
  expect(
    await runProgram(`
(define c1 #\\c)
(define c2 #\\f)

(char=? c1 c1)
(char=? c1 c2)
(char=? c2 c1)
(char=? c2 c2)

(char<? c1 c1)
(char<? c1 c2)
(char<? c2 c1)
(char<? c2 c2)

(char>? c1 c1)
(char>? c1 c2)
(char>? c2 c1)
(char>? c2 c2)

(char<=? c1 c1)
(char<=? c1 c2)
(char<=? c2 c1)
(char<=? c2 c2)

(char>=? c1 c1)
(char>=? c1 c2)
(char>=? c2 c1)
(char>=? c2 c2)

(define c3 #\\A)
(define c4 #\\d)

(char-ci=? c3 c3)
(char-ci=? c3 c4)
(char-ci=? c4 c3)
(char-ci=? c4 c4)

(char-ci<? c3 c3)
(char-ci<? c3 c4)
(char-ci<? c4 c3)
(char-ci<? c4 c4)

(char-ci>? c3 c3)
(char-ci>? c3 c4)
(char-ci>? c4 c3)
(char-ci>? c4 c4)

(char-ci<=? c3 c3)
(char-ci<=? c3 c4)
(char-ci<=? c4 c3)
(char-ci<=? c4 c4)

(char-ci>=? c3 c3)
(char-ci>=? c3 c4)
(char-ci>=? c4 c3)
(char-ci>=? c4 c4)
`),
  ).toEqual([
    '#t',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#f',
    '#f',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
    '#t',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#f',
    '#f',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
  ])
})

test('char-ops', async () => {
  expect(
    await runProgram(`
(digit-value #\\5)
(digit-value #\\0)

(char->integer #\\a)
(integer->char 97)

(char-upcase #\\a)
(char-upcase #\\A)
(char-downcase #\\a)
(char-downcase #\\A)
(char-foldcase #\\a)
(char-foldcase #\\A)
`),
  ).toEqual([
    '5',
    '0',
    '97',
    '#\\a',
    '#\\A',
    '#\\A',
    '#\\a',
    '#\\a',
    '#\\a',
    '#\\a',
  ])
})

test('char-pred', async () => {
  expect(
    await runProgram(`
(char-alphabetic? #\\c)
(char-alphabetic? #\\5)
(char-alphabetic? #\\space)

(char-numeric? #\\c)
(char-numeric? #\\5)
(char-numeric? #\\space)

(char-whitespace? #\\c)
(char-whitespace? #\\5)
(char-whitespace? #\\space)

(char-upper-case? #\\c)
(char-upper-case? #\\F)
(char-upper-case? #\\newline)

(char-lower-case? #\\c)
(char-lower-case? #\\F)
(char-lower-case? #\\newline)
`),
  ).toEqual([
    '#t',
    '#f',
    '#f',
    '#f',
    '#t',
    '#f',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#f',
    '#t',
    '#f',
    '#f',
  ])
})

// TODO: skipped because L.callScamperFn now always throws "Javascript
// library functions can no longer call Scamper functions" - compose and |>
// both call their function arguments via callScamperFn, so any composition
// of more than one function fails immediately. Needs compose/pipe rewritten
// in Scamper itself (like all-satisfy? in prelude.scm) before this can pass.
test('compose', async () => {
  expect(
    await runProgram(`
(define inc
  (lambda (x) (+ x 1)))

(inc 1)

((compose inc) 1)

((compose inc inc inc inc inc) 1)

(|> 1 inc)

(|> 1 inc inc inc inc inc)

(|> "hello"
    string->list
    (lambda (l) (filter (lambda (c) (not (char=? c #\\l))) l))
    list->string)

((compose length
          (lambda (l) (filter (lambda (n) (even? n)) l)))
 (range 10))

(define string-reverse (o list->string reverse string->list))

(string-reverse "hello")
`),
  ).toEqual(['2', '2', '6', '2', '6', '"heo"', '5', '"olleh"'])
})

test('cons-pair', async () => {
  expect(
    await runProgram(`
(cons #t #f)
(cons 1 2)
(cons "hi" "bye")
(cons "a" "b")
(cons 0.003 100)
(pair 1 2)
(pair #t #f)
(pair "hi" "bye")
(pair "a" "b")
(pair 0.003 100)
`),
  ).toEqual([
    // `cons` requires a list tail, and since #541 its contract is what says so,
    // in the same words as every other rejected argument.
    'Runtime error: (cons) expected a list as the second argument, received boolean',
    'Runtime error: (cons) expected a list as the second argument, received number',
    'Runtime error: (cons) expected a list as the second argument, received string',
    'Runtime error: (cons) expected a list as the second argument, received string',
    'Runtime error: (cons) expected a list as the second argument, received number',
    '(pair 1 2)',
    '(pair #t #f)',
    '(pair "hi" "bye")',
    '(pair "a" "b")',
    '(pair 0.003 100)',
  ])
})

test('contract-check-map', async () => {
  expect(
    await runProgram(`
(map char-upcase (list "h" "e" "l" "l" "o"))
`),
  ).toEqual([
    'Runtime error: (char-upcase) expected a char as the first argument, received string',
  ])
})

test('equal', async () => {
  expect(
    await runProgram(`
(equal? 4 4)
(equal? 10 20)
(equal? "Hello" "Hello")
(equal? "Hello" "HELLO")
(equal? 4 "4")
(equal? 4 4.0)
`),
  ).toEqual(['#t', '#f', '#t', '#f', '#f', '#t'])
})

// eq? and eqv? (#641). Scamper had only `equal?`, so `(equal? (ref 1) (ref 1))`
// was `#t` and nothing told two reference cells apart -- exactly the
// distinction a lesson on aliasing needs. The two predicates coincide under
// Scamper's value representation, so they are one native under two names; the
// last test here is what keeps "they coincide" a checked claim rather than a
// docstring promise.
describe('eq-eqv', () => {
  test('two separately created reference cells are not the same cell', async () => {
    expect(
      await runProgram(`
(eq? (ref 1) (ref 1))
(eqv? (ref 1) (ref 1))
(equal? (ref 1) (ref 1))
(let ([r (ref 1)]) (eq? r r))
(let ([r (ref 1)]) (eqv? r r))
`),
    ).toEqual(['#f', '#f', '#t', '#t', '#t'])
  })

  test('a fresh vector or map is equal? to its twin but not eq? to it', async () => {
    expect(
      await runProgram(`
(eq? (vector 1 2) (vector 1 2))
(eqv? (vector 1 2) (vector 1 2))
(equal? (vector 1 2) (vector 1 2))
(let ([v (vector 1 2)]) (eq? v v))
(eq? (hash-set {} "a" 1) (hash-set {} "a" 1))
(eqv? (hash-set {} "a" 1) (hash-set {} "a" 1))
(equal? (hash-set {} "a" 1) (hash-set {} "a" 1))
(let ([m (hash-set {} "a" 1)]) (eq? m m))
`),
    ).toEqual(['#f', '#f', '#t', '#t', '#f', '#f', '#t', '#t'])
  })

  // Characters are the one atom Scamper represents as a wrapped object, freshly
  // built at every read, so a bare `===` would answer `#f` here -- and R7RS
  // requires two `char=?` characters to be `eqv?`.
  test('characters that look the same are the same', async () => {
    expect(
      await runProgram(`
(eqv? #\\a #\\a)
(eq? #\\a #\\a)
(eqv? #\\a #\\b)
(eqv? #\\a "a")
`),
    ).toEqual(['#t', '#t', '#f', '#f'])
  })

  test('strings and numbers answer as equal? does', async () => {
    expect(
      await runProgram(`
(eqv? "abc" "abc")
(eq? "abc" "abc")
(eqv? "abc" (string-append "ab" "c"))
(eqv? "abc" "abd")
(eqv? 4 4)
(eqv? 4 5)
(eqv? 2 2.0)
(eqv? 0 -0)
(eqv? (sqrt -1) (sqrt -1))
(eqv? 4 "4")
`),
    ).toEqual(['#t', '#t', '#t', '#f', '#t', '#f', '#t', '#t', '#f', '#f'])
  })

  test('null and the booleans are themselves', async () => {
    expect(
      await runProgram(`
(eqv? null null)
(eq? null null)
(eqv? #t #t)
(eqv? #f #f)
(eqv? #t #f)
(eqv? #f null)
`),
    ).toEqual(['#t', '#t', '#t', '#t', '#f', '#f'])
  })

  test('two identical lambdas are two procedures; a name is one', async () => {
    expect(
      await runProgram(`
(eq? (lambda (x) x) (lambda (x) x))
(eqv? (lambda (x) x) (lambda (x) x))
(let ([f (lambda (x) x)]) (eq? f f))
(eq? car car)
(eqv? car car)
(eq? car cdr)
`),
    ).toEqual(['#f', '#f', '#t', '#t', '#t', '#f'])
  })

  // The docstrings say eq? is an alias for eqv?; this is that claim, checked.
  test('eq? and eqv? agree on every value a student can hand them', async () => {
    expect(
      await runProgram(`
(define agree? (lambda (a b) (equal? (eq? a b) (eqv? a b))))
(define r (ref 1))
(define v (vector 1 2))
(and (agree? r (ref 1))
     (agree? r r)
     (agree? v (vector 1 2))
     (agree? v v)
     (agree? #\\a #\\a)
     (agree? #\\a #\\b)
     (agree? "a" "a")
     (agree? 2 2.0)
     (agree? 0 -0)
     (agree? (sqrt -1) (sqrt -1))
     (agree? null null)
     (agree? #t #f)
     (agree? car car)
     (agree? (lambda (x) x) (lambda (x) x)))
`),
    ).toEqual(['#t'])
  })

  test('both take exactly two arguments', async () => {
    expect(
      await runProgram(`
(eq? 1)
(eqv? 1)
(eq? 1 2 3)
`),
    ).toEqual([
      'Runtime error: (eq?) Arity mismatch in function call: expected 2 arguments, got 1',
      'Runtime error: (eqv?) Arity mismatch in function call: expected 2 arguments, got 1',
      'Runtime error: (eq?) Arity mismatch in function call: expected 2 arguments, got 3',
    ])
  })
})

test('error', async () => {
  expect(
    await runProgram(`
(error "This is an example runtime error")
`),
  ).toEqual([
    'Runtime error: (error) This is an example runtime error',
  ])
})

test('error-then-hole', async () => {
  // A failed statement aborts only itself, so the hole in the next one is
  // still reached.
  expect(
    await runProgram(`
(error "existing")
(+ 5 ??)
`),
  ).toEqual([
    'Runtime error: (error) existing',
    'Runtime error: Hole encountered in program!',
  ])
})

test('exp-log', async () => {
  expect(
    await runProgram(`
(exp 13)
(exp 0.71)
(exp 111)
(exp 4)
(exp 6.1)
(exp -5)
(exp -0.69)
(exp 89)
(exp 0)
(exp -0.10000000000000009)
(log 13)
(log 0.71)
(log 111)
(log 4)
(log 6.1)
`),
  ).toEqual([
    '442413.3920089205',
    '2.0339912586467506',
    '1.609487066961518e+48',
    '54.598150033144236',
    '445.85777008251677',
    '0.006737946999085467',
    '0.5015760690660556',
    '4.489612819174345e+38',
    '1',
    '0.9048374180359595',
    '2.5649493574615367',
    '-0.342490308946776',
    '4.709530201312334',
    '1.3862943611198906',
    '1.8082887711792655',
  ])
})

test('expt', async () => {
  expect(
    await runProgram(`
(expt 7 2)
(expt 0.2 0.5)
(expt 100 1)
(expt 2.0 2)
(expt 3.0 3.1)
`),
  ).toEqual(['49', '0.4472135954999579', '100', '4', '30.135325698915423'])
})

// TODO: skipped because L.callScamperFn now always throws "Javascript
// library functions can no longer call Scamper functions" - JS libs can no
// longer invoke Scamper closures/functions directly.
test('filter-fold-reduce', async () => {
  expect(
    await runProgram(`
(filter string? (list 4 "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" #t "HelloWorld" "HelloWorld" "HelloWorld" list))
(filter procedure? (list string-length list? + - "true" #f = string?))
(filter null? (list (pair 2 4) (pair "a" "b") (pair "first" "second") (list) (list 4 5 6)))
(filter list? (list (pair 2 4) (pair "a" "b") (pair "first" "second") (list) (list 4 5 6)))
(fold + 5 (list 0 1 2 3 4))
(fold - 5 (list 10 9 8 7 6))
(reduce + (list 5 0 1 2 3 4))
(reduce - (list 5 10 9 8 7 6))
(fold-right - 5 (list 10 9 8 7 6))
(reduce-right - (list 10 9 8 7 6 5))
`),
  ).toEqual([
    '(list "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld")',
    '(list [Function: string-length] [Function: list?] [Function: +] [Function: -] [Function: =] [Function: string?])',
    '(list null)',
    '(list null (list 4 5 6))',
    '15',
    '-35',
    '15',
    '-35',
    '3',
    '3',
  ])
})

test('floor-ceiling', async () => {
  expect(
    await runProgram(`
(floor 0.71)
(floor 111)
(floor 6.1)
(floor 0.69)
(floor 0.10000000000000009)
(floor 0)
(ceiling 0.71)
(ceiling 111)
(ceiling 6.1)
(ceiling 0.69)
(ceiling 0.10000000000000009)
(ceiling 0)
`),
  ).toEqual(['0', '111', '6', '0', '0', '0', '1', '111', '7', '1', '1', '0'])
})

test('gt-geq', async () => {
  expect(
    await runProgram(`
(> 4 5)
(> 5.0 4.99)
(> 0 0.1)
(> 7 9)
(>= 5.0 5)
(>= 5.1 5)
(>= 10 5)
(>= 0.02 0.03)
(>= 0.01 0.02)
`),
  ).toEqual(['#f', '#t', '#f', '#f', '#t', '#t', '#t', '#f', '#f'])
})

test('implies-xor', async () => {
  expect(
    await runProgram(`
(implies #t #f)
(implies #f #f)
(implies #t #t)
(implies #f #t)
(xor #t #f)
(xor #f #f)
(xor #t #t)
(xor #f #t)
`),
  ).toEqual(['#f', '#t', '#t', '#t', '#t', '#f', '#f', '#t'])
})

test('index-of', async () => {
  expect(
    await runProgram(`
(define l (list "a" "b" "c" "d" "e"))

(index-of "a" l)
(index-of "b" l)
(index-of "c" l)
(index-of "d" l)
(index-of "e" l)
(index-of "f" l)
`),
  ).toEqual(['0', '1', '2', '3', '4', '-1'])
})

// Argument order standardized in #103: index-of takes the value first, matching
// R7RS's member/assoc family -- (member obj list), (assoc obj alist) -- rather
// than the data-first order the accessors (list-ref, vector-ref) use.
test('index-of takes the value first', async () => {
  expect(
    await runProgram(`
(index-of 3 (list 1 2 3 4))
(index-of 9 (list 1 2 3))
(index-of 1 null)
`),
  ).toEqual(['2', '-1', '-1'])
})

// member? (#771) is a boolean stand-in for R7RS member, whose tail-or-#f
// answer could not be an `if` guard here. Value first, like index-of.
test('member?', async () => {
  expect(
    await runProgram(`
(member? "a" (list "a" "b" "c"))
(member? "c" (list "a" "b" "c"))
(member? "d" (list "a" "b" "c"))
(member? 1 null)
(member? (list 1 2) (list (list 0) (list 1 2)))
(member? 1 (list (list 1)))
(member? #\\a (string->list "abc"))
(member? 2 (list 2.0))
(member? 1 5)
`),
  ).toEqual([
    '#t',
    '#t',
    '#f',
    '#f',
    // compared with equal?, so a structurally equal list is found...
    '#t',
    // ...but membership does not reach inside nested lists
    '#f',
    // chars and numbers compare as equal? does, not by identity
    '#t',
    '#t',
    'Runtime error: (member?) expected a list as the second argument, received number',
  ])
})

test('integer', async () => {
  expect(
    await runProgram(`
(integer? 5)
(integer? 78.0)
(integer? "5")
(integer? (/ 10 2))
(integer? 5.5)
`),
  ).toEqual(['#t', '#t', '#f', '#t', '#f'])
})

// l-s and r-s (#571). The operators here are deliberately non-commutative:
// with `+` the two are indistinguishable, so a test that only used it would
// pass even if both fixed the same side. The `+` pair below says so explicitly.
test('l-s-r-s', async () => {
  expect(
    await runProgram(`
((l-s - 10) 3)
((r-s - 10) 3)
((l-s / 12) 4)
((r-s / 12) 4)
((l-s string-append "ab") "cd")
((r-s string-append "ab") "cd")
((l-s + 1) 2)
((r-s + 1) 2)
(map (l-s * 2) (list 1 2 3))
(filter (r-s > 2) (list 1 2 3 4))
(map (r-s expt 2) (list 1 2 3 4))
((compose (l-s + 1) (r-s - 1)) 10)
(|> 10 (r-s - 1) (l-s * 3))
`),
  ).toEqual([
    '7', // (- 10 3)
    '-7', // (- 3 10)
    '3', // (/ 12 4)
    '0.3333333333333333', // (/ 4 12)
    '"abcd"',
    '"cdab"',
    '3', // commutative: the two agree, which is the point of including it
    '3',
    '(list 2 4 6)',
    '(list 3 4)', // (r-s > 2) reads as "greater than 2"
    '(list 1 4 9 16)', // (r-s expt 2) reads as "squared"
    '10', // (+ 1 (- 10 1))
    '27', // (* 3 (- 10 1))
  ])
})

test('l-s-r-s reject a non-procedure', async () => {
  for (const name of ['l-s', 'r-s']) {
    expect(await runProgram(`((${name} 5 1) 2)`)).toEqual([
      `Runtime error: (${name}) expected a procedure as the first argument, received number`,
    ])
  }
})

// A section fixes one argument of a *two*-argument procedure, deliberately --
// #571 settled on that rather than a rest parameter, which would have to decide
// where the fixed argument goes for a variadic `f`. Pinned so the limit reads as
// a decision, and so its error stays the plain arity one.
test('l-s-r-s section only a two-argument procedure', async () => {
  for (const name of ['l-s', 'r-s']) {
    expect(
      await runProgram(`
(define f (lambda (a b c) (+ a b c)))
((${name} f 1) 2)
`),
    ).toEqual([
      'Runtime error: (f) Arity mismatch in function call: expected 3 arguments, got 2',
    ])
  }
})

// https://github.com/slag-plt/scamper/issues/709
//
// The identity function, requested for coursework. It is the unit of
// `compose`, so `(compose f id)` is `f`, and it is what a higher-order
// procedure wants when an element should pass through unchanged.
test('id', async () => {
  expect(
    await runProgram(`
(id 5)
(id "hello")
(id #t)
(id null)
(id (list 1 2 3))
(id (pair 1 2))
(map id (list 1 2 3))
((compose id) 7)
((compose id id) 7)
((compose id (lambda (x) (+ x 1))) 1)
((compose (lambda (x) (+ x 1)) id) 1)
((o id (lambda (x) (+ x 1))) 1)
(|> 5 id id)
(let ([v (list 1 2)]) (eq? v (id v)))
(let ([r (ref 1)]) (eq? r (id r)))
`),
  ).toEqual([
    '5',
    '"hello"',
    '#t',
    'null',
    '(list 1 2 3)',
    '(pair 1 2)',
    '(list 1 2 3)',
    // the unit of composition, on either side: composing with id changes nothing
    '7',
    '7',
    '2',
    '2',
    '2',
    '5',
    // and it returns the argument itself, not something equal to it
    '#t',
    '#t',
  ])
})

// `id` takes exactly one argument, and its docstring says `any`, so the only
// thing its contract can report is the arity.
test('id takes exactly one argument', async () => {
  expect(await runProgram('(id)')).toEqual([
    'Runtime error: (id) Arity mismatch in function call: expected 1 argument, got 0',
  ])
  expect(await runProgram('(id 1 2)')).toEqual([
    'Runtime error: (id) Arity mismatch in function call: expected 1 argument, got 2',
  ])
})

// The objection #709 has to answer: `id` is an extremely likely student
// variable name -- a student id, a record id, a lambda parameter. Every binding
// form shadows the export and runs, and the program means what the student
// wrote. A *local* binder is silent besides, which scope checking states
// outright (scope.ts, "local shadowing is allowed across scopes"); a top-level
// `(define id ...)` warns that a global is already defined, exactly as
// `(define map 1)` does and as `(define add1 ...)` began to when #572 added
// add1 -- pinned by 'redefining a prelude binding' in test/scheme/scope.test.ts.
// That warning is the whole cost of the name, and it does not stop the program:
// the student's definition still wins, as the last case here shows.
test('id is shadowed by student code', async () => {
  expect(
    await runProgram(`
(define make-student (lambda (id name) (list id name)))
(make-student 1234 "sam")
(let ([id 7]) (* id 6))
(let ([id 1]) (let ([j (+ id 1)]) j))
(match (list 1 2) [(cons id rest) id])
(struct student (id name))
(student-id (student 1234 "sam"))
(define id 99)
id
`),
  ).toEqual([
    // a lambda parameter named id
    '(list 1234 "sam")',
    // a let binding named id
    '42',
    '2',
    // a match pattern binding id
    '1',
    // a struct field named id (the define itself displays nothing)
    '1234',
    // the student's own top-level definition of id, which wins
    '99',
  ])
})

test('length', async () => {
  expect(
    await runProgram(`
(length (list 28 0 "know"))
(length (list))
(length (list 1 2 3 4 5))
`),
  ).toEqual(['3', '0', '5'])
})

test('list-makeList', async () => {
  expect(
    await runProgram(`
(list "ab" "ba")
(list 1 2 3)
(list)
(list #t #t #t #t)
(list #f #f #f #f)
(make-list 2 "a")
(make-list 10 "HelloWorld")
(make-list 5 10)
(make-list 2 #t)
(make-list 2 "abab")
(make-list 0 "")
`),
  ).toEqual([
    '(list "ab" "ba")',
    '(list 1 2 3)',
    'null',
    '(list #t #t #t #t)',
    '(list #f #f #f #f)',
    '(list "a" "a")',
    '(list "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld" "HelloWorld")',
    '(list 10 10 10 10 10)',
    '(list #t #t)',
    '(list "abab" "abab")',
    'null',
  ])
})

test('list-ref', async () => {
  expect(
    await runProgram(`
(define l (list 1 2 3 4 5))

(list-ref l 0)
(list-ref l 1)
(list-ref l 2)
(list-ref l 3)
(list-ref l 4)
`),
  ).toEqual(['1', '2', '3', '4', '5'])
})

test('list-tail', async () => {
  expect(
    await runProgram(`
(define l (list 1 2 3 4 5))

(list-tail l 0)

(list-tail l 3)

(list-tail l 5)

(list-drop l 0)

(list-drop l 3)

(list-drop l 5)
`),
  ).toEqual([
    '(list 1 2 3 4 5)',
    '(list 4 5)',
    'null',
    '(list 1 2 3 4 5)',
    '(list 4 5)',
    'null',
  ])
})

test('list-take', async () => {
  expect(
    await runProgram(`
(define l (list 1 2 3 4 5))

(list-take l 0)

(list-take l 3)

(list-take l 5)
`),
  ).toEqual(['null', '(list 1 2 3)', '(list 1 2 3 4 5)'])
})

test('lt-leq', async () => {
  expect(
    await runProgram(`
(< 4 5)
(< 5.0 5)
(< 0 0.1)
(< 7 9)
(<= 5.0 5)
(<= 5.1 5)
(<= 10 5)
(<= 0.02 0.02)
(<= 0.01 0.02)
`),
  ).toEqual(['#t', '#f', '#t', '#t', '#t', '#f', '#f', '#t', '#t'])
})

test('min-max', async () => {
  expect(
    await runProgram(`
(min 4 7 2)
(min 0.01 0.2 0.5)
(min 100 10 1)
(min 2.0 2)
(min 3.0 3.1)
(min -5)
(min 1 1 1 1 1 1 1)
(max 4 7 2)
(max 0.01 0.2 0.5)
(max 100 10 1)
(max 2.0 2)
(max 3.0 3.1)
(max -5)
(max 1 1 1 1 1 1 1)
`),
  ).toEqual([
    '2',
    '0.01',
    '1',
    '2',
    '3',
    '-5',
    '1',
    '7',
    '0.5',
    '100',
    '2',
    '3.1',
    '-5',
    '1',
  ])
})

test('nanQ', async () => {
  expect(
    await runProgram(`
(nan? "nan")
(nan? 34)
(nan? 0.1)
(nan? 0.0)
(nan? -3)
`),
  ).toEqual(['#f', '#f', '#f', '#f', '#f'])
})

test('nand-nor', async () => {
  expect(
    await runProgram(`
(nand #t #f #t #f #t #f)
(nand #f #f #f)
(nand #t #t #t)
(nand #t #f)
(nand #t #f #f #f)
(nor #t #f #t #f #t #f)
(nor #f #f #f)
(nor #t #t #t)
(nor #t #f)
(nor #t #f #f #f)
`),
  ).toEqual(['#t', '#t', '#f', '#t', '#t', '#f', '#t', '#f', '#f', '#f'])
})

test('not-boolean', async () => {
  // N.B., unlike standard Scheme (where any non-#f value is truthy), we are
  // stricter: `not`'s docstring declares its param `boolean?`, so a
  // non-boolean argument is a contract violation, enforced by the
  // docstring-derived wrapper in contract.ts.
  expect(
    await runProgram(`
(not #t)
(not #f)
(not 1)
(boolean? #t)
(boolean? #f)
(boolean? 0)
(boolean? 2)
(boolean? 1)
`),
  ).toEqual([
    '#f',
    '#t',
    'Runtime error: (not) expected a boolean as the first argument, received number',
    '#t',
    '#t',
    '#f',
    '#f',
    '#f',
  ])
})

// true? and false? (#772) take any value, as Clojure's do: with no truthiness,
// only #t itself is true? and only #f itself is false?.
test('true?-false?', async () => {
  expect(
    await runProgram(`
(true? #t)
(true? #f)
(false? #f)
(false? #t)
(true? 1)
(false? 0)
(true? "#t")
(false? null)
(false? "")
`),
  ).toEqual(['#t', '#f', '#t', '#f', '#f', '#f', '#f', '#f', '#f'])
})

test('nullQ-listQ', async () => {
  expect(
    await runProgram(`
(null? (list))
(null? (list "ab" "ba"))
(null? (list 1 2 3))
(null? (list ""))
(null? (list))
(list? (list))
(list? (list "ab" "ba"))
(list? (list 1 2 3))
(list? (list ""))
(list? (pair "hello" "world"))
`),
  ).toEqual(['#t', '#f', '#f', '#f', '#t', '#t', '#t', '#t', '#t', '#f'])
})

test('number', async () => {
  expect(
    await runProgram(`
(number? 56)
(number? "56")
(number? 56.2)
(number? (/ 56 2))
(number? 56.0)
`),
  ).toEqual(['#t', '#f', '#t', '#t', '#t'])
})

test('numeq', async () => {
  expect(
    await runProgram(`
(= 4 5)
(= 5.0 5)
(= 0 0.1)
(= 7 9)
(= 5.0 5)
(= 5.1 5)
(= 10 5)
(= 0.02 0.03)
(= 0.01 0.01)
`),
  ).toEqual(['#f', '#t', '#f', '#f', '#t', '#f', '#f', '#f', '#t'])
})

test('odd-even', async () => {
  expect(
    await runProgram(`
(odd? 2)
(odd? (- 10 9))
(odd? 0.0)
(odd? (- 7 4))
(odd? 8)
(even? 2)
(even? 1)
(even? (- 7 3))
(even? 8)
(even? 0.0)
`),
  ).toEqual(['#f', '#t', '#f', '#t', '#f', '#t', '#f', '#t', '#t', '#t'])
})

test('pairQ', async () => {
  expect(
    await runProgram(`
(pair? (pair #t #f))
(pair? (+ 1 2))
(pair? "bye")
(pair? (pair "a" "b"))
(pair? (/ 100 1))
`),
  ).toEqual(['#t', '#f', '#f', '#t', '#f'])
})

// cons? (#748), the predicate for "this value is a non-empty list" -- the same
// test as nonempty-list?, which the prelude has had since #256. The pair cases
// are the point of the request: a cons cell is not a pair here, so the two
// predicates partition what car and cdr accept rather than overlapping.
test('consQ', async () => {
  expect(
    await runProgram(`
(cons? (cons 1 null))
(cons? (list 1 2 3))
(cons? null)
(cons? (pair 1 2))
(cons? 5)
(cons? "abc")
(cons? (vector 1 2))
(nonempty-list? (cons 1 null))
(nonempty-list? null)
`),
  ).toEqual([
    // a cons cell, however it was built
    '#t',
    '#t',
    // the empty list is a list, but not a cons cell
    '#f',
    // a pair is its own type, following Clojure -- see docs/DIFFERENCES.md
    '#f',
    // nothing else is
    '#f',
    '#f',
    '#f',
    // and it agrees with the synonym it is bound to
    '#t',
    '#f',
  ])
})

test('consQ-arity', async () => {
  expect(
    await runProgram(`
(cons? (list 1) (list 2))
`),
  ).toEqual([
    'Runtime error: (cons?) Arity mismatch in function call: expected 1 argument, got 2',
  ])
})

test('plus-minus', async () => {
  expect(
    await runProgram(`
(+ 4 7 2)
(+ 0.01 0.2 0.5)
(+ 100 10 1)
(+ 2.0 2)
(+ 3.0 3.1)
(- 4 7 2)
(- 0.01 0.2 0.5)
(- 100 10 1)
(- 2.0 2)
(- 3.0 3.1)
`),
  ).toEqual([
    '13',
    '0.71',
    '111',
    '4',
    '6.1',
    '-5',
    '-0.69',
    '89',
    '0',
    '-0.10000000000000009',
  ])
})

test('positive-negative', async () => {
  expect(
    await runProgram(`
(positive? -0.002)
(positive? (- 7 10))
(positive? 0.0)
(positive? (- 7 3))
(positive? (- 7.8 7.7))
(negative? (- 7.8 7.7))
(negative? -0.1)
(negative? (- 7 10))
(negative? 0)
(negative? (- 7 4))
`),
  ).toEqual(['#f', '#f', '#f', '#t', '#t', '#f', '#t', '#t', '#f', '#f'])
})

test('random', async () => {
  // N.B., random can no longer be driven through map/reduce pipelines (see
  // #248), so we call it directly many times and assert every result is an
  // integer in [0, n) -- no determinism required.
  const results = await runProgram(
    Array.from({ length: 100 }, () => '(random 5)').join('\n'),
  )
  for (const r of results) {
    const v = Number(r)
    expect(Number.isInteger(v)).toBe(true)
    expect(v).toBeGreaterThanOrEqual(0)
    expect(v).toBeLessThan(5)
  }
})

test('range', async () => {
  expect(
    await runProgram(`
(range 10)

(range 50)

(range 0)

(range -1)

(range 5 10)

(range -3 5)

(range 10 5)

(range 5 -3)

(range 0 10 2)

(range 10 5 -1)

(range 10 0 -3)
`),
  ).toEqual([
    '(list 0 1 2 3 4 5 6 7 8 9)',
    '(list 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49)',
    'null',
    'null',
    '(list 5 6 7 8 9)',
    '(list -3 -2 -1 0 1 2 3 4)',
    'null',
    'null',
    '(list 0 2 4 6 8)',
    '(list 10 9 8 7 6)',
    '(list 10 7 4 1)',
  ])
})

// N.B., regression test for vector-range's docstring having declared 2
// fixed params (beg, end) when prelude_vectorRange is fully variadic like
// range -- the 1- and 2-arg calls below used to fail with a spurious arity
// error before the contract wrapper's arity matched the implementation.
test('vector-range', async () => {
  expect(
    await runProgram(`
(vector-range 10)

(vector-range 50)

(vector-range 0)

(vector-range -1)

(vector-range 5 10)

(vector-range -3 5)

(vector-range 10 5)

(vector-range 5 -3)

(vector-range 0 10 2)

(vector-range 10 5 -1)

(vector-range 10 0 -3)
`),
  ).toEqual([
    '(vector 0 1 2 3 4 5 6 7 8 9)',
    '(vector 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49)',
    '(vector)',
    '(vector)',
    '(vector 5 6 7 8 9)',
    '(vector -3 -2 -1 0 1 2 3 4)',
    '(vector)',
    '(vector)',
    '(vector 0 2 4 6 8)',
    '(vector 10 9 8 7 6)',
    '(vector 10 7 4 1)',
  ])
})

test('real', async () => {
  expect(
    await runProgram(`
(real? 56)
(real? 56.2)
(real? "56.2")
(real? (/ 50 2))
(real? (/ 51 2))
`),
  ).toEqual(['#t', '#t', '#f', '#t', '#t'])
})

test('remainder-modulo', async () => {
  expect(
    await runProgram(`
(remainder 7 2)
(remainder 35 9)
(remainder 2 2)
(modulo 7 2)
(modulo 35 9)
(modulo 2 2)
`),
  ).toEqual(['1', '8', '0', '1', '8', '0'])
})

test('sin-cos-tan', async () => {
  expect(
    await runProgram(`
(sin 13)
(sin 0.71)
(sin 111)
(sin 4)
(sin 6.1)
(sin -5)
(sin -0.69)
(sin 89)
(sin 0)
(cos 13)
(cos 0.71)
(cos 111)
(cos 4)
(cos 6.1)
(cos -5)
(cos -0.69)
(cos 89)
(cos 0)
(tan 13)
(tan 0.71)
(tan 111)
(tan 4)
(tan 6.1)
(tan -5)
(tan -0.69)
(tan 89)
(tan 0)
`),
  ).toEqual([
    '0.4201670368266409',
    '0.6518337710215366',
    '-0.8645514486106083',
    '-0.7568024953079282',
    '-0.18216250427209588',
    '0.9589242746631385',
    '-0.6365371822219679',
    '0.8600694058124532',
    '0',
    '0.9074467814501962',
    '0.7583618759905082',
    '-0.5025443191453852',
    '-0.6536436208636119',
    '0.9832684384425845',
    '0.28366218546322625',
    '0.7712460149971067',
    '0.5101770449416689',
    '1',
    '0.4630211329364896',
    '0.8595286652169407',
    '1.7203486651303583',
    '1.1578212823495777',
    '-0.18526223068913525',
    '3.380515006246586',
    '-0.8253361052690248',
    '1.6858253705060158',
    '0',
  ])
})

test('sqr-sqrt', async () => {
  expect(
    await runProgram(`
(sqr 0.71)
(sqr 111)
(sqr 6.1)
(sqr 0.69)
(sqr 0.10000000000000009)
(sqr 0)
(sqrt 0.5041)
(sqrt 12321)
(sqrt 37.21)
(sqrt 0.4761)
(sqrt 0.01)
(sqrt 0)
`),
  ).toEqual([
    '0.5041',
    '12321',
    '37.209999999999994',
    '0.4760999999999999',
    '0.010000000000000018',
    '0',
    '0.71',
    '111',
    '6.1',
    '0.6900000000000001',
    '0.1',
    '0',
  ])
})

test('string-append', async () => {
  expect(
    await runProgram(`
(string-append "hello" " " "world!")
(string-append "hi")
`),
  ).toEqual(['"hello world!"', '"hi"'])
})

test('string-comp', async () => {
  expect(
    await runProgram(`
(define s1 "hello world!")
(define s2 "hello zoo!")

(string=? s1 s1)
(string=? s1 s2)
(string=? s2 s1)
(string=? s2 s2)

(string<? s1 s1)
(string<? s1 s2)
(string<? s2 s1)
(string<? s2 s2)

(string>? s1 s1)
(string>? s1 s2)
(string>? s2 s1)
(string>? s2 s2)

(string<=? s1 s1)
(string<=? s1 s2)
(string<=? s2 s1)
(string<=? s2 s2)

(string>=? s1 s1)
(string>=? s1 s2)
(string>=? s2 s1)
(string>=? s2 s2)

(define s3 "HEllo World!")
(define s4 "heLLo zoo!")

(string-ci=? s3 s3)
(string-ci=? s3 s4)
(string-ci=? s4 s3)
(string-ci=? s4 s4)

(string-ci<? s3 s3)
(string-ci<? s3 s4)
(string-ci<? s4 s3)
(string-ci<? s4 s4)

(string-ci>? s3 s3)
(string-ci>? s3 s4)
(string-ci>? s4 s3)
(string-ci>? s4 s4)

(string-ci<=? s3 s3)
(string-ci<=? s3 s4)
(string-ci<=? s4 s3)
(string-ci<=? s4 s4)

(string-ci>=? s3 s3)
(string-ci>=? s3 s4)
(string-ci>=? s4 s3)
(string-ci>=? s4 s4)
`),
  ).toEqual([
    '#t',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#f',
    '#f',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
    '#t',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#f',
    '#f',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
  ])
})

test('string-length', async () => {
  expect(
    await runProgram(`
(string-length "hello world")
(string-length "")
(string-length "\n\n\n\n\n")
`),
  ).toEqual(['11', '0', '5'])
})

test('string-length-ref', async () => {
  expect(
    await runProgram(`
(string-length "HelloWorld")
(string-length "Hello woww World")
(string-length "")
(string-length "00110011")
(string-length "1234567")
(string-ref "HelloWorld" 7)
(string-ref "Hello woww World" 10)
(string-ref " " 0)
(string-ref "00110011" 3)
(string-ref "1234567" 5)
`),
  ).toEqual([
    '10',
    '16',
    '0',
    '8',
    '7',
    '#\\r',
    '#\\space',
    '#\\space',
    '#\\1',
    '#\\6',
  ])
})

// TODO: skipped because L.callScamperFn now always throws "Javascript
// library functions can no longer call Scamper functions" - JS libs can no
// longer invoke Scamper closures/functions directly.
test('string-map', async () => {
  expect(
    await runProgram(`
(string-map char-upcase "hello world")
(string-map char-downcase "")
(string-map char-upcase "a")
(string-map (lambda (c) c) "abc")
(string-map char-downcase "ABC123")
`),
  ).toEqual([
    '"HELLO WORLD"',
    // empty string is the base case
    '""',
    // single character
    '"A"',
    // identity leaves the string unchanged
    '"abc"',
    // non-alphabetic characters are left alone by char-downcase
    '"abc123"',
  ])
})

test('string-number-conversions', async () => {
  expect(
    await runProgram(`
(number->string 9)
(number->string 0.4472135954999579)
(number->string 100)
(number->string 4)
(number->string 30.135325698915423)
(string->number "9")
(string->number "0.4472135954999579")
(string->number "100")
(string->number "4")
(string->number "30.135325698915423")
`),
  ).toEqual([
    '"9"',
    '"0.4472135954999579"',
    '"100"',
    '"4"',
    '"30.135325698915423"',
    '9',
    '0.4472135954999579',
    '100',
    '4',
    '30.135325698915423',
  ])
})

// string->number's optional radix (#642). R7RS defines (string->number s radix);
// only the one-argument form existed.
test('string-to-number-radix', async () => {
  expect(
    await runProgram(`
(string->number "1010" 2)
(string->number "-101" 2)
(string->number "17" 8)
(string->number "ff" 16)
(string->number "FF" 16)
(string->number "1e3" 16)
(string->number "z" 36)
`),
  ).toEqual(['10', '-5', '15', '255', '255', '483', '35'])
})

// A digit outside the base, and the three ways `parseInt` would have answered
// something plausible instead of #f: it prefix-parses, it tolerates surrounding
// whitespace, and it truncates at a dot.
test('string-to-number-radix-non-numerals', async () => {
  expect(
    await runProgram(`
(string->number "2" 2)
(string->number "18" 8)
(string->number "0x10" 16)
(string->number "" 2)
(string->number "12abc" 10)
(string->number "  10 " 2)
(string->number "101.1" 2)
`),
  ).toEqual(['#f', '#f', '#f', '#f', '#f', '#f', '#f'])
})

// Radix 10 is the default radix, so the two spellings must agree exactly --
// including on the decimal forms no other base accepts.
test('string-to-number-radix-ten-matches-default', async () => {
  expect(
    await runProgram(`
(string->number "1e3" 10)
(string->number "1e3")
(string->number "3.5" 10)
(string->number "3.5")
(string->number "+5" 10)
(string->number ".5" 10)
`),
  ).toEqual(['1000', '1000', '3.5', '3.5', '5', '0.5'])
})

// A radix outside 2-36 raises rather than answering #f: #f already means "this
// string does not denote a number", so conflating the two would hide a typo'd
// radix behind a plausible answer. A non-integer radix never reaches the
// native -- the docstring's contract catches it -- and a third argument is
// beyond the signature's ceiling.
test('string-to-number-radix-errors', async () => {
  expect(
    await runProgram(`
(string->number "10" 1)
(string->number "10" 37)
(string->number "10" 2.5)
(string->number "10" 2 3)
`),
  ).toEqual([
    'Runtime error: (string->number) string->number: radix 1 is not between 2 and 36',
    'Runtime error: (string->number) string->number: radix 37 is not between 2 and 36',
    'Runtime error: (string->number) expected an integer as the second argument, received floating point number',
    'Runtime error: (string->number) Arity mismatch in function call: expected at most 2 arguments, got 3',
  ])
})

test('string-ops', async () => {
  expect(
    await runProgram(`
(make-string 5 #\\a)
(make-string 0 #\\c)
(string-upcase "aCcD01-E")
(string-downcase "aCcD01-E")
(string-foldcase "aCcD01-E")
(substring "hello world" 3 7)
(string->list "hello world")
(list->string (list #\\h #\\e #\\l #\\l #\\o #\\space #\\w #\\o #\\r #\\l #\\d))
`),
  ).toEqual([
    '"aaaaa"',
    '""',
    '"ACCD01-E"',
    '"accd01-e"',
    '"accd01-e"',
    '"lo w"',
    '(list #\\h #\\e #\\l #\\l #\\o #\\space #\\w #\\o #\\r #\\l #\\d)',
    '"hello world"',
  ])
})

// https://github.com/slag-plt/scamper/issues/711
//
// `string-titlecase`, as Racket has it. Racket's rule is Unicode's, not a
// whitespace split: the first *cased* character of each word is titlecased and
// every later one is downcased, so leading digits and punctuation do not use
// up the capital ("y2k" is "Y2k", "123abc" is "123Abc"), and an apostrophe
// does not start a new word ("don't" is "Don't", not "Don'T"). A hyphen,
// however, does. Whitespace is copied through untouched, so a double space
// stays a double space.
//
// The first two cases are the examples Racket's own documentation shows.
test('string-titlecase', async () => {
  expect(
    await runProgram(`
(string-titlecase "aBC  twO")
(string-titlecase "y2k")
(string-titlecase "hello world")
(string-titlecase "HELLO WORLD")
(string-titlecase "Hello World")
(string-titlecase "hello  world")
(string-titlecase "don't")
(string-titlecase "o'brien")
(string-titlecase "O'BRIEN")
(string-titlecase "123abc")
(string-titlecase "3com makes routers.")
(string-titlecase "hello-world")
(string-titlecase "mary-jane o'brien")
(string-titlecase "(hello)")
(string-titlecase "foo_bar")
(string-titlecase "foo‿bar")
`),
  ).toEqual([
    // Racket's documented examples
    '"Abc  Two"',
    '"Y2k"',
    '"Hello World"',
    '"Hello World"',
    '"Hello World"',
    // whitespace is copied through, so the double space survives
    '"Hello  World"',
    // an apostrophe does not begin a new word
    '"Don\'t"',
    '"O\'brien"',
    '"O\'brien"',
    // a leading digit does not use up the capital
    '"123Abc"',
    '"3Com Makes Routers."',
    // a hyphen *does* begin a new word, where an apostrophe does not; a
    // whitespace-only split would answer "Hello-world" here
    '"Hello-World"',
    '"Mary-Jane O\'brien"',
    '"(Hello)"',
    // connector punctuation joins a word instead of ending one: UAX#29 makes
    // it Word_Break=ExtendNumLet, a joiner. The underscore is the one anybody
    // types; U+203F pins that the other nine behave the same way.
    '"Foo_bar"',
    '"Foo‿bar"',
  ])
})

// The boundaries: nothing to capitalize, and nothing at all.
test('string-titlecase edge cases', async () => {
  expect(
    await runProgram(`
(string-titlecase "")
(string-titlecase "a")
(string-titlecase "A")
(string-titlecase " ")
(string-titlecase "   ")
(string-titlecase "123")
(string-titlecase "hello\\tworld")
(string-titlecase "hello\\nworld")
(string-titlecase "  leading")
(string-titlecase "trailing  ")
`),
  ).toEqual([
    '""',
    '"A"',
    '"A"',
    '" "',
    '"   "',
    '"123"',
    // every whitespace character separates words, not just the space
    '"Hello\\tWorld"',
    '"Hello\\nWorld"',
    '"  Leading"',
    '"Trailing  "',
  ])
})

// Non-ASCII goes through the same Unicode case mapping `string-upcase` and
// `string-downcase` use, so an accented letter titlecases as itself.
test('string-titlecase is Unicode-aware', async () => {
  expect(
    await runProgram(`
(string-titlecase "ñino")
(string-titlecase "ÉCOLE")
(string-titlecase "main straße")
(string-titlecase "𐐨ungla")
`),
  ).toEqual([
    '"Ñino"',
    '"École"',
    '"Main Straße"',
    // a cased character outside the BMP is two UTF-16 units, so capitalizing
    // the first unit alone would have left the word untouched
    '"𐐀ungla"',
  ])
})

test('string-titlecase rejects a non-string', async () => {
  expect(await runProgram('(string-titlecase 5)')).toEqual([
    'Runtime error: (string-titlecase) expected a string as the first argument, received number',
  ])
  expect(await runProgram('(string-titlecase)')).toEqual([
    'Runtime error: (string-titlecase) Arity mismatch in function call: expected 1 argument, got 0',
  ])
})

test('string-split', async () => {
  expect(
    await runProgram(`
(string-split "Twas brillig and the slithy toves" " ")
`),
  ).toEqual(['(list "Twas" "brillig" "and" "the" "slithy" "toves")'])
})

test('string-split-append', async () => {
  expect(
    await runProgram(`
(string-split "HelloWorld" "w")
(string-split "Hello woww World" "w")
(string-split "" "")
(string-split "00110011" "1")
(string-split "1234567" "5")
(string-append "HelloWorld" "Hello woww World" )
(string-append " " "00110011" "1234567" )
(string-append "1234567" "89101112" "13141516")
`),
  ).toEqual([
    '(list "HelloWorld")',
    '(list "Hello " "o" "" " World")',
    'null',
    // The trailing "1" is a separator at the end of the string, so it is
    // trimmed rather than left behind as an empty piece (#437).
    '(list "00" "" "00" "")',
    '(list "1234" "67")',
    '"HelloWorldHello woww World"',
    '" 001100111234567"',
    '"12345678910111213141516"',
  ])
})

test('stringQ-procedure', async () => {
  expect(
    await runProgram(`
(string? (pair #t #f))
(string? 1)
(string? "bye")
(string? "a")
(string? 100)
(procedure? (pair #t #f))
(procedure? list)
(procedure? "bye")
(procedure? +)
(procedure? string-length)
`),
  ).toEqual(['#f', '#f', '#t', '#t', '#f', '#f', '#t', '#f', '#t', '#t'])
})

// #608: the readings call these functions, so the predicate exists under that
// name too. Same test as procedure?, which stays.
test('function?', async () => {
  expect(
    await runProgram(`
(function? (pair #t #f))
(function? list)
(function? "bye")
(function? +)
(function? string-length)
(function? (lambda (x) x))
(function? function?)
(function? procedure?)
`),
  ).toEqual(['#f', '#t', '#f', '#t', '#t', '#t', '#t', '#t'])
})

// The two names answer alike for anything at all, which is the only promise
// #608 makes about them.
test('function? and procedure? never disagree', async () => {
  expect(
    await runProgram(`
(define vs (list 0 "a" #\\a #t null (list 1) (vector 1) (pair 1 2)
                 car (lambda (x) x) (ref 0) void))
(equal? (map function? vs) (map procedure? vs))
`),
  ).toEqual(['#t'])
})

test('times-div', async () => {
  expect(
    await runProgram(`
(* 4 7 2)
(* 0.01 0.2 0.5)
(* 100 10 1)
(* 2.0 2)
(* 3.0 3.1)
(/ 4 7 2)
(/ 0.01 0.2 0.5)
(/ 100 10 1)
(/ 2.0 2)
(/ 3.0 3.1)
`),
  ).toEqual([
    '56',
    '0.001',
    '1000',
    '4',
    '9.3',
    '0.2857142857142857',
    '0.09999999999999999',
    '10',
    '1',
    '0.9677419354838709',
  ])
})

test('truncate-round', async () => {
  expect(
    await runProgram(`
(truncate 0.71)
(truncate 111)
(truncate 6.1)
(truncate 0.69)
(truncate 0.10000000000000009)
(truncate 0)
(round 0.71)
(round 111)
(round 6.1)
(round 0.69)
(round 0.10000000000000009)
(round 0)
`),
  ).toEqual(['0', '111', '6', '0', '0', '0', '1', '111', '6', '1', '0', '0'])
})

// TODO: skipped because L.callScamperFn now always throws "Javascript
// library functions can no longer call Scamper functions" - JS libs can no
// longer invoke Scamper closures/functions directly.
test('vector-immutable', async () => {
  expect(
    await runProgram(`
(define empty (vector))

empty

(vector? empty)

(vector-length empty)

(define non-empty (vector 1 2 3 4 5))

non-empty

(vector? non-empty)

(vector-length non-empty)

(vector-ref non-empty 2)

(vector-ref non-empty 4)

(vector-map (lambda (x) (+ x 1)) non-empty)

(define range-test (vector-range 0 35 5))

range-test

(vector-filter (lambda (x) (= (remainder x 3) 0)) range-test)

(vector-map * (vector 1 2 3) (vector 4 5 6))

(define append-result (vector-append (vector 1 2) (vector 3 4 5) (vector 6 7 8 9) (vector 10)))

(vector-length append-result)

append-result

(vector-append)

(vector-append (vector) (vector 1 2) (vector) (vector 3) (vector) (vector 4 5))
`),
  ).toEqual([
    '(vector)',
    '#t',
    '0',
    '(vector 1 2 3 4 5)',
    '#t',
    '5',
    '3',
    '5',
    '(vector 2 3 4 5 6)',
    '(vector 0 5 10 15 20 25 30)',
    '(vector 0 15 30)',
    '(vector 4 10 18)',
    '10',
    '(vector 1 2 3 4 5 6 7 8 9 10)',
    '(vector)',
    '(vector 1 2 3 4 5)',
  ])
})

test('vector-mutable', async () => {
  expect(
    await runProgram(`
(define sample-vector (vector "alpha" "beta" "gamma" "delta" "epsilon"))
sample-vector
(vector-set! sample-vector 2 "zeta")
sample-vector
(vector-set! sample-vector 0 "foo")
sample-vector
(vector-set! sample-vector 2 -38.72)
sample-vector
(vector-fill! sample-vector "woot")
sample-vector
`),
  ).toEqual([
    '(vector "alpha" "beta" "gamma" "delta" "epsilon")',
    'void',
    '(vector "alpha" "beta" "zeta" "delta" "epsilon")',
    'void',
    '(vector "foo" "beta" "zeta" "delta" "epsilon")',
    'void',
    '(vector "foo" "beta" -38.72 "delta" "epsilon")',
    'void',
    '(vector "woot" "woot" "woot" "woot" "woot")',
  ])
})

// with-handler runs a thunk; the first thunk completes normally (returning 6),
// the second raises, so the handler runs on the error message.
test('with-handler', async () => {
  expect(
    await runProgram(`
(with-handler
  (lambda (err) (string-append "This is the error that was generated: " err))
  (lambda () (+ 1 2 3)))

(with-handler
  (lambda (err) (string-append "This is the error that was generated: " err))
  (lambda () (error "oh no, an error!")))

`),
  ).toEqual(['6', '"This is the error that was generated: oh no, an error!"'])
})

test('zero', async () => {
  expect(
    await runProgram(`
(zero? 0.002)
(zero? 0.1)
(zero? 0.0)
(zero? 0)
(zero? 1)
`),
  ).toEqual(['#f', '#f', '#t', '#t', '#f'])
})

////////////////////////////////////////////////////////////////////////////////
// Numeric & Comparison Operations

test('nanQ-actual-nan', async () => {
  // `(/ 0.0 0.0)` used to produce NaN, but division by zero now errors (#258).
  // `(sqrt -1)` is a NaN source that does not go through a zero divisor.
  expect(
    await runProgram(`
(nan? (sqrt -1))
`),
  ).toEqual(['#t'])
})

test('gt-equal', async () => {
  expect(
    await runProgram(`
(> 5 5)
(> 5.0 5)
`),
  ).toEqual(['#f', '#f'])
})

test('div-zero', async () => {
  // Fixed (#258): division by zero now raises a clean runtime error instead of
  // silently yielding Infinity/NaN. See test/regressions/division-by-zero for
  // the full matrix (variadic mid-chain, unary, 0/0, quotient/modulo/remainder).
  expect(
    await runProgram(`
(/ 5 0)
`),
  ).toEqual([
    expect.stringContaining('/: division by zero'),
  ])
})

test('quotient-negative-zero', async () => {
  // The zero-divisor case used to yield Infinity; it now errors (#258). Valid
  // negative-argument quotients are unaffected.
  expect(
    await runProgram(`
(quotient -7 2)
(quotient 7 -2)
(quotient -7 -2)
`),
  ).toEqual(['-3', '-3', '3'])
  expect(await runProgram('(quotient 5 0)')).toEqual([
    expect.stringContaining('quotient: division by zero'),
  ])
})

test('remainder-negative', async () => {
  expect(
    await runProgram(`
(remainder -7 2)
(remainder 7 -2)
(remainder -7 -2)
`),
  ).toEqual(['-1', '1', '-1'])
})

test('modulo-negative-divisor', async () => {
  expect(
    await runProgram(`
(modulo -7 2)
(modulo 7 -2)
(modulo -7 -2)
`),
  ).toEqual(['1', '-1', '-1'])
})

test('floor-negative', async () => {
  expect(
    await runProgram(`
(floor -2.1)
`),
  ).toEqual(['-3'])
})

test('truncate-negative', async () => {
  expect(
    await runProgram(`
(truncate -2.1)
`),
  ).toEqual(['-2'])
})

test('round-negative-tie', async () => {
  expect(
    await runProgram(`
(round -6.1)
(round 2.5)
(round -2.5)
`),
  ).toEqual(['-6', '3', '-2'])
})

test('sqrt-negative', async () => {
  expect(
    await runProgram(`
(sqrt -1)
`),
  ).toEqual(['NaN'])
})

test('expt-zero-negative-exponent', async () => {
  expect(
    await runProgram(`
(expt 5 0)
(expt 2 -1)
`),
  ).toEqual(['1', '0.5'])
})

test('log-domain-edge', async () => {
  expect(
    await runProgram(`
(log 0)
(log -1)
`),
  ).toEqual(['-Infinity', 'NaN'])
})

test('asin-boundary', async () => {
  expect(
    await runProgram(`
(asin 1)
(asin -1)
`),
  ).toEqual(['1.5707963267948966', '-1.5707963267948966'])
})

test('number-to-string-negative-zero', async () => {
  expect(
    await runProgram(`
(number->string -5)
(number->string 0)
`),
  ).toEqual(['"-5"', '"0"'])
})

test('string-to-number-negative', async () => {
  expect(
    await runProgram(`
(string->number "-5")
`),
  ).toEqual(['-5'])
})

test('=-eps', async () => {
  // N.B., =-eps's docstring declares its param `n : number?`, so a
  // non-number argument is a contract violation.
  expect(
    await runProgram(`
((=-eps 0.5) 1 1.3)
((=-eps 0.1) 1 2)
(define close? (=-eps 0.01))
(close? 3.001 3.002)
(=-eps "a")
`),
  ).toEqual([
    '#t',
    '#f',
    '#t',
    'Runtime error: (=-eps) expected a number as the first argument, received string',
  ])
})

////////////////////////////////////////////////////////////////////////////////
// Pairs & List Accessors (car/cdr family)

describe('list accessors (c[ad]+r family) - empty-list failures', () => {
  // N.B., car/cdr now carry an `(or/p pair? nonempty-list?)` contract, and the
  // whole c[ad]+r family is defined as Scheme compositions over them, so every
  // member rejects the empty list with the same clean contract error (#256)
  // instead of leaking a raw JS TypeError. The innermost (rightmost) accessor
  // letter decides which primitive first sees null: `a` -> car, `d` -> cdr.
  //
  // Each member carries that contract itself, so the empty list fails the
  // member's own check rather than an inner call's -- which is what keeps this
  // message intact now that a call the library makes to itself runs without
  // its contract check (#476).
  const members = [
    'car', 'cdr', 'caar', 'cadr', 'cdar', 'cddr', 'caaar', 'cadar', 'cdaar',
    'cddar', 'caadr', 'caddr', 'cdadr', 'cdddr', 'caaaar', 'cadaar', 'cdaaar',
    'cddaar', 'caadar', 'caddar', 'cdadar', 'cdddar', 'caaadr', 'cadadr',
    'cdaadr', 'cddadr', 'caaddr', 'cadddr', 'cdaddr', 'cddddr',
  ]

  test.each(members)('%s rejects the empty list', async (name) => {
    expect(await runProgram(`(${name} (list))`)).toEqual([
      `Runtime error: (${name}) expected pair or nonempty-list as the first argument, received null`,
    ])
  })
})

////////////////////////////////////////////////////////////////////////////////
// Core List, Association-List, Sort & Character Operations

test('cons-list', async () => {
  expect(
    await runProgram(`
(cons 1 (list 2 3))
(cons "a" (list))
(cons #t (list #f 1 2))
`),
  ).toEqual([
    '(list 1 2 3)',
    '(list "a")',
    '(list #t #f 1 2)',
  ])
})

test('list-ref-out-of-range', async () => {
  expect(
    await runProgram(`
(list-ref (list 1 2 3) 3)
`),
  ).toEqual([
    'Runtime error: (list-ref) list-ref: index 3 out of bounds of list',
  ])
})

test('list-tail-out-of-range', async () => {
  expect(
    await runProgram(`
(list-tail (list 1 2 3) 4)
`),
  ).toEqual(['null'])
})

test('list-take-out-of-range', async () => {
  expect(
    await runProgram(`
(list-take (list 1 2 3) 4)
`),
  ).toEqual(['(list 1 2 3)'])
})

test('list-drop-out-of-range', async () => {
  expect(
    await runProgram(`
(list-drop (list 1 2 3) 4)
`),
  ).toEqual(['null'])
})

test('assoc-ref-missing-key', async () => {
  // The key is rendered as Scamper would show it, so a string reads as one --
  // and a key that is not a primitive says what it is rather than
  // "[object Object]", which is what plain interpolation gave (#154).
  expect(
    await runProgram(`
(assoc-ref "z" (list (pair "a" 1) (pair "b" 2)))
`),
  ).toEqual([
    'Runtime error: (assoc-ref) assoc-ref: key "z" not found in association list',
  ])
})

test('assoc-set-new-key', async () => {
  expect(
    await runProgram(`
(assoc-set "c" 3 (list (pair "a" 1) (pair "b" 2)))
`),
  ).toEqual(['(list (pair "a" 1) (pair "b" 2) (pair "c" 3))'])
})

test('sort', async () => {
  expect(
    await runProgram(`
(sort (list) <)
(sort (list 42) <)
(sort (list 3 1 2) <)
(sort (list 1 2 3 4 5) <)
(sort (list 5 4 3 2 1) <)
(sort (list 3 1 2 3 1 2) <)
(sort (list 3 1 2) >)
(sort (list "banana" "apple" "cherry") string<?)
`),
  ).toEqual([
    // base cases: empty and singleton are returned unchanged
    'null',
    '(list 42)',
    // standard sort
    '(list 1 2 3)',
    // already-sorted and reverse-sorted inputs
    '(list 1 2 3 4 5)',
    '(list 1 2 3 4 5)',
    // duplicates are all kept
    '(list 1 1 2 2 3 3)',
    // a > comparator sorts in descending order
    '(list 3 2 1)',
    // sorting strings with a string comparator
    '(list "apple" "banana" "cherry")',
  ])
})

test('sort-contract', async () => {
  expect(
    await runProgram(`
(sort 5 <)
(sort (list 1 2) 5)
`),
  ).toEqual([
    'Runtime error: (sort) expected a list as the first argument, received number',
    'Runtime error: (sort) expected a procedure as the second argument, received number',
  ])
})

test('any-of', async () => {
  expect(
    await runProgram(`
((any-of odd?) 3)
((any-of odd?) 4)
((any-of odd? even?) 3)
((any-of odd? even?) 4)
((any-of positive? negative?) 0)
((any-of number? string? procedure?) "hi")
((any-of number? string?) #t)
`),
  ).toEqual([
    // single predicate: reduces to that predicate
    '#t',
    '#f',
    // several predicates: true if any holds
    '#t',
    '#t',
    // none hold
    '#f',
    // first non-matching predicates are skipped once one matches
    '#t',
    // no predicate matches
    '#f',
  ])
})

test('all-of', async () => {
  expect(
    await runProgram(`
((all-of odd?) 3)
((all-of odd?) 4)
((all-of odd? positive?) 3)
((all-of odd? positive?) -3)
((all-of number? string?) 5)
((all-of number? positive? even?) 4)
`),
  ).toEqual([
    // single predicate: reduces to that predicate
    '#t',
    '#f',
    // several predicates: true only if all hold
    '#t',
    '#f',
    '#f',
    '#t',
  ])
})

// non (#740): a predicate's negation as a value. Naming the result is what the
// request is for -- `(define non-empty? (non null?))` -- so the composition
// cases matter as much as the direct ones.
test('non', async () => {
  expect(
    await runProgram(`
((non odd?) 3)
((non odd?) 4)
((non null?) (list 1 2))
((non null?) null)
((non number?) "hi")
(define non-empty? (non null?))
(non-empty? (list 1))
(non-empty? null)
(filter (non even?) (list 1 2 3 4 5))
((non (non odd?)) 3)
((non (any-of odd? negative?)) 4)
`),
  ).toEqual([
    // the plain negation
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    // naming it, which is what the request is about
    '#t',
    '#f',
    // it is an ordinary predicate, so it composes
    '(list 1 3 5)',
    '#t',
    '#t',
  ])
})

test('non-contract', async () => {
  expect(
    await runProgram(`
(non 5)
`),
  ).toEqual([
    'Runtime error: (non) expected a procedure as the first argument, received number',
  ])
})

// non applies `not` by its top-level name, which reaches it without its
// contract (#553/#476). `prelude_not` is guarded for exactly this call -- an
// unguarded `!x` coerces, so a pred? answering a non-boolean made this answer
// #f instead of saying so -- and names `not` as the party at fault rather than
// its own Javascript spelling (#683).
test('non reports a predicate that does not answer a boolean', async () => {
  expect(
    await runProgram(`
((non (lambda (v) 5)) 1)
((non (lambda (v) "no")) 1)
((non (lambda (v) null)) 1)
`),
  ).toEqual([
    'Runtime error: (not) not: expected a boolean',
    'Runtime error: (not) not: expected a boolean',
    'Runtime error: (not) not: expected a boolean',
  ])
})

test('list-of', async () => {
  expect(
    await runProgram(`
((list-of number?) (list))
((list-of number?) (list 1 2 3))
((list-of number?) (list 1 "a" 3))
((list-of number?) 5)
((list-of number?) "a")
((list-of string?) (list "a" "b"))
((list-of procedure?) (list + - map))
`),
  ).toEqual([
    // empty list vacuously satisfies any element predicate
    '#t',
    // every element satisfies the predicate
    '#t',
    // one element fails
    '#f',
    // a non-list is never a list-of anything
    '#f',
    '#f',
    '#t',
    '#t',
  ])
})

test('list-of-contract', async () => {
  expect(
    await runProgram(`
(list-of 5)
`),
  ).toEqual([
    'Runtime error: (list-of) expected a procedure as the first argument, received number',
  ])
})

// vector-of (#747), list-of's counterpart. The list cases are deliberate: the
// two predicates are disjoint, so neither is true of what the other describes.
test('vector-of', async () => {
  expect(
    await runProgram(`
((vector-of number?) (vector))
((vector-of number?) (vector 1 2 3))
((vector-of number?) (vector 1 "a" 3))
((vector-of number?) (vector "a"))
((vector-of number?) 5)
((vector-of number?) (list 1 2 3))
((list-of number?) (vector 1 2 3))
((vector-of string?) (vector "a" "b"))
((vector-of procedure?) (vector + - map))
((vector-of (vector-of number?)) (vector (vector 1) (vector 2 3)))
`),
  ).toEqual([
    // the empty vector vacuously satisfies any element predicate
    '#t',
    // every element satisfies the predicate
    '#t',
    // one element fails
    '#f',
    '#f',
    // a non-vector is never a vector-of anything, a list included
    '#f',
    '#f',
    // and the converse: list-of is not true of a vector
    '#f',
    '#t',
    '#t',
    // it is an ordinary predicate, so it nests
    '#t',
  ])
})

test('vector-of-contract', async () => {
  expect(
    await runProgram(`
(vector-of 5)
`),
  ).toEqual([
    'Runtime error: (vector-of) expected a procedure as the first argument, received number',
  ])
})

test('digit-value-not-digit', async () => {
  expect(
    await runProgram(`
(digit-value #\\a)
`),
  ).toEqual([
    'Runtime error: (digit-value) digit-value: #\\a is not a decimal digit',
  ])
})

test('charQ', async () => {
  expect(
    await runProgram(`
(char? #\\a)
(char? "a")
(char? 5)
(char? #t)
`),
  ).toEqual(['#t', '#f', '#f', '#f'])
})

test('charQ-arity', async () => {
  expect(
    await runProgram(`
(char?)
(char? #\\a #\\b)
`),
  ).toEqual([
    'Runtime error: (char?) Arity mismatch in function call: expected 1 argument, got 0',
    'Runtime error: (char?) Arity mismatch in function call: expected 1 argument, got 2',
  ])
})

////////////////////////////////////////////////////////////////////////////////
// Strings

test('string-constructor', async () => {
  expect(
    await runProgram(`
(string #\\a #\\b #\\c)
(string "a")
`),
  ).toEqual([
    '"abc"',
    'Runtime error: (string) expected every value of c1 to be a char, but at least one was not',
  ])
})

test('string-vector-conversions', async () => {
  expect(
    await runProgram(`
(string->vector "abc")
(vector->string (vector #\\a #\\b #\\c))
(string->vector 5)
(vector->string "abc")
`),
  ).toEqual([
    '(vector #\\a #\\b #\\c)',
    '"abc"',
    'Runtime error: (string->vector) expected a string as the first argument, received number',
    'Runtime error: (vector->string) expected a vector as the first argument, received string',
  ])
})

test('string-contains', async () => {
  expect(
    await runProgram(`
(string-contains "hello world" "wor")
(string-contains "hello" "xyz")
(string-contains "hello" "")
(string-contains 5 "a")
`),
  ).toEqual([
    '#t',
    '#f',
    '#t',
    'Runtime error: (string-contains) expected a string as the first argument, received number',
  ])
})

test('string-split-vector', async () => {
  expect(
    await runProgram(`
(string-split-vector "a,b,c" ",")
(string-split-vector 5 ",")
`),
  ).toEqual([
    '(vector "a" "b" "c")',
    'Runtime error: (string-split-vector) expected a string as the first argument, received number',
  ])
})

test('string-list-empty', async () => {
  expect(
    await runProgram(`
(string->list "")
(list->string (list))
`),
  ).toEqual(['null', '""'])
})

test('substring-bounds', async () => {
  expect(
    await runProgram(`
(substring "hello" 2 2)
(substring "hello" 0 5)
`),
  ).toEqual(['""', '"hello"'])
})

////////////////////////////////////////////////////////////////////////////////
// Vectors

test('vectorQ', async () => {
  expect(
    await runProgram(`
(vector? (vector 1 2 3))
(vector? (vector))
(vector? (list 1 2 3))
(vector? "hello")
(vector? 5)
(vector?)
(vector? 5 6)
`),
  ).toEqual([
    '#t',
    '#t',
    '#f',
    '#f',
    '#f',
    'Runtime error: (vector?) Arity mismatch in function call: expected 1 argument, got 0',
    'Runtime error: (vector?) Arity mismatch in function call: expected 1 argument, got 2',
  ])
})

test('make-vector', async () => {
  expect(
    await runProgram(`
(make-vector 3 "a")
(make-vector 0 "a")
(make-vector 5 #t)
(make-vector "a" 1)
`),
  ).toEqual([
    '(vector "a" "a" "a")',
    '(vector)',
    '(vector #t #t #t #t #t)',
    'Runtime error: (make-vector) expected a nonnegative-integer as the first argument, received string',
  ])
})

test('vector-length', async () => {
  expect(
    await runProgram(`
(vector-length (vector 1 2 3))
(vector-length (vector))
(vector-length 5)
`),
  ).toEqual([
    '3',
    '0',
    'Runtime error: (vector-length) expected a vector as the first argument, received number',
  ])
})

test('vector-ref', async () => {
  // #257: an out-of-range index (>= length or negative) now raises a clean bounds error
  expect(
    await runProgram(`
(vector-ref (vector 1 2 3) 0)
(vector-ref (vector 1 2 3) 2)
(vector-ref 5 0)
(vector-ref (vector 1 2 3) 5)
(vector-ref (vector 1 2 3) -1)
`),
  ).toEqual([
    '1',
    '3',
    'Runtime error: (vector-ref) expected a vector as the first argument, received number',
    'Runtime error: (vector-ref) vector-ref: index 5 out of bounds of vector',
    'Runtime error: (vector-ref) vector-ref: index -1 out of bounds of vector',
  ])
})

test('vector-append', async () => {
  expect(
    await runProgram(`
(vector-append (vector 1 2) (vector 3 4 5))
(vector-append (vector 1 2) (list 3 4))
(vector-append)
`),
  ).toEqual([
    '(vector 1 2 3 4 5)',
    'Runtime error: (vector-append) expected every value of v1 to be a vector, but at least one was not',
    '(vector)',
  ])
})

test('vector-to-list', async () => {
  expect(
    await runProgram(`
(vector->list (vector 1 2 3))
(vector->list (vector))
(vector->list (list 1 2 3))
`),
  ).toEqual([
    '(list 1 2 3)',
    'null',
    'Runtime error: (vector->list) expected a vector as the first argument, received list',
  ])
})

test('list-to-vector', async () => {
  expect(
    await runProgram(`
(list->vector (list 1 2 3))
(list->vector (list))
(list->vector (vector 1 2 3))
`),
  ).toEqual([
    '(vector 1 2 3)',
    '(vector)',
    'Runtime error: (list->vector) expected a list as the first argument, received vector',
  ])
})

test('vector-set-out-of-range', async () => {
  // #257: an out-of-range index (>= length or negative) now raises a clean
  // bounds error and leaves the vector unchanged, rather than growing it with
  // holes (too-large index) or silently no-op'ing (negative index).
  expect(
    await runProgram(`
(define v (vector 1 2 3))
(vector-set! v 5 10)
v
(vector-length v)
(define v2 (vector 1 2 3))
(vector-set! v2 -1 10)
v2
`),
  ).toEqual([
    'Runtime error: (vector-set!) vector-set!: index 5 out of bounds of vector',
    '(vector 1 2 3)',
    '3',
    'Runtime error: (vector-set!) vector-set!: index -1 out of bounds of vector',
    '(vector 1 2 3)',
  ])
})

test('vector-empty', async () => {
  expect(
    await runProgram(`
(vector)
`),
  ).toEqual(['(vector)'])
})

////////////////////////////////////////////////////////////////////////////////
// Constants, References & Misc/Control

test('voidQ', async () => {
  expect(
    await runProgram(`
(void? void)
(void? 5)
(void?)
`),
  ).toEqual([
    '#t',
    '#f',
    'Runtime error: (void?) Arity mismatch in function call: expected 1 argument, got 0',
  ])
})

test('ignore', async () => {
  expect(
    await runProgram(`
(ignore 5)
(ignore)
`),
  ).toEqual([
    // Void, as the docstring always said: the hiding is the web renderers'
    // job, not the value's (#596). The text renderer has no way to hide, so it
    // still names it here, as it does for any other void-valued call.
    'void',
    'Runtime error: (ignore) Arity mismatch in function call: expected 1 argument, got 0',
  ])
})

test('set-maximum-recursion-depth', async () => {
  expect(
    await runProgram(`
(set-maximum-recursion-depth! 100)
(set-maximum-recursion-depth! -1)
(set-maximum-recursion-depth! 1000000)
(set-maximum-recursion-depth! "lots")
(set-maximum-recursion-depth!)
`),
  ).toEqual([
    'void',
    'Runtime error: (set-maximum-recursion-depth!) expects a whole number between 1 and 200000, but was given -1',
    'Runtime error: (set-maximum-recursion-depth!) expects a whole number between 1 and 200000, but was given 1000000',
    'Runtime error: (set-maximum-recursion-depth!) expected an integer as the first argument, received string',
    'Runtime error: (set-maximum-recursion-depth!) Arity mismatch in function call: expected 1 argument, got 0',
  ])
})

test('string-to-words', async () => {
  expect(
    await runProgram(`
(string->words "Hello, world! How are you?")
(string->words "")
(string->words "....")
(string->words 5)
`),
  ).toEqual([
    '(list "Hello" "world" "How" "are" "you")',
    'null',
    '(list "...")',
    'Runtime error: (string->words) expected a string as the first argument, received number',
  ])
})

test('ref-cells', async () => {
  expect(
    await runProgram(`
(define r (ref 5))
r
(ref? r)
(ref? 5)
(deref r)
(ref-set! r 10)
(deref r)
(ref)
(ref?)
(deref 5)
(ref-set! 5 10)
`),
  ).toEqual([
    '(ref 5)',
    '#t',
    '#f',
    '5',
    'void',
    '10',
    'Runtime error: (ref) Arity mismatch in function call: expected 1 argument, got 0',
    'Runtime error: (ref?) Arity mismatch in function call: expected 1 argument, got 0',
    'Runtime error: (deref) expected a ref as the first argument, received number',
    'Runtime error: (ref-set!) expected a ref as the first argument, received number',
  ])
})

// N.B., `else` was a constant here too until #639 made it a reserved word; it
// is now a `cond` clause's keyword and never a value. See
// test/regressions/else-is-reserved.test.ts.
test('constants', async () => {
  expect(
    await runProgram(`
null
pi
π
void
(null)
(pi)
(π)
(void)
`),
  ).toEqual([
    'null',
    '3.141592653589793',
    '3.141592653589793',
    'void',
    'Runtime error: Not a function or closure: null',
    'Runtime error: Not a function or closure: 3.141592653589793',
    'Runtime error: Not a function or closure: 3.141592653589793',
    'Runtime error: Not a function or closure: void',
  ])
})

// with-file blocks the fiber to load the file (SuspendSignal / Scheduler
// `block-on`) and applies the callback in Scheme, so its happy path only runs
// under the scheduler -- which is what runProgram drives.
//
// N.B., this happy path went untested for a while -- the CLI was the only thing
// exercising it -- which is part of why a scheduler bug on the block-on path
// survived (see the block-on tests in test/lpm/scheduler.test.ts). These cases
// are behavior coverage, though, not a guard for that invariant: they pass
// either way. The scheduler's own tests are what pin it down.
describe('with-file', () => {
  // N.B., the backend is a global, so it is restored afterwards -- otherwise every
  // test *following* this block would silently run against the mock.
  let previousFS: FS | undefined

  beforeEach(async () => {
    previousFS = tryGetFS()
    const fs = await MockFileSystem.create()
    await fs.saveFile('greet.txt', 'hello\nthere\n')
    setBackend(localBackend(fs))
  })

  afterEach(() => {
    if (previousFS !== undefined) {
      setBackend(localBackend(previousFS))
    }
  })

  test('passes the file contents to its callback', async () => {
    expect(
      await runProgram(`
(with-file "greet.txt" (lambda (s) (string-length s)))
`),
    ).toEqual(['12'])
  })

  test('returns the callback result, which renders at the top level', async () => {
    expect(
      await runProgram(`
(with-file "greet.txt" (lambda (s) s))
`),
      // N.B., the newlines render as `\n` escapes, not as real line breaks: a
      // rendered string literal is now always a single flat line.
    ).toEqual(['"hello\\nthere\\n"'])
  })

  test('a missing file raises a runtime error', async () => {
    expect(
      await runProgram(`
(with-file "nope.txt" (lambda (s) s))
`),
    ).toEqual(['Runtime error: File "nope.txt" does not exist'])
  })

  test('a missing file is catchable by with-handler', async () => {
    // The idiomatic (with-handler h (lambda () (with-file ...))) shape: the
    // rejection routes through fiber.handleError rather than unwinding.
    expect(
      await runProgram(`
(with-handler (lambda (e) "caught") (lambda () (with-file "nope.txt" (lambda (s) s))))
`),
    ).toEqual(['"caught"'])
  })

  test('rejects a non-string filename via its contract', async () => {
    expect(
      await runProgram(`
(with-file 5 (lambda (s) s))
`),
    ).toEqual(['Runtime error: (with-file) expected a string as the first argument, received number'])
  })
})

test('with-file-chooser', async () => {
  expect(
    await runProgram(`
(with-file-chooser (lambda (s) s))
(with-file-chooser 5)
`),
  ).toEqual([
    '(reactive-file-chooser [Function: ##anonymous##])',
    'Runtime error: (with-file-chooser) expected a procedure as the first argument, received number',
  ])
})

test('random-wrong-type', async () => {
  expect(
    await runProgram(`
(random "a")
`),
  ).toEqual([
    'Runtime error: (random) expected a positive-integer as the first argument, received string',
  ])
})

////////////////////////////////////////////////////////////////////////////////
// Non-callback logic & error branches

test('string->number-invalid', async () => {
  // Fixed (#255): a non-numeral string returns #f (per R7RS) rather than
  // leaking a double-wrapped internal JS exception.
  expect(await runProgram('(string->number "abc")')).toEqual(['#f'])
})

test('char-compare-single-arg', async () => {
  // N.B., this asserted `#t` -- "vacuously true", exercising
  // pairwiseSatisfies' length<=1 branch -- until #648. R7RS-small gives every
  // comparison two arguments before the ellipsis, and a student who wrote
  // `(char=? a)` for `(char=? a b)` got a silent `#t`, so the arity floor is
  // now two and the vacuous branch is unreachable from a program.
  expect(await runProgram('(char=? #\\a)')).toEqual([
    'Runtime error: (char=?) Arity mismatch in function call: expected at least 2 arguments, got 1',
  ])
})

test('list->string-non-char', async () => {
  expect(await runProgram('(list->string (list 1 2))')).toEqual([
    'Runtime error: (list->string) list->string: list contains non-character element: number',
  ])
})

test('vector-range-errors', async () => {
  expect(await runProgram('(vector-range)')).toEqual([
    'Runtime error: (vector-range) Arity mismatch in function call: expected at least 1 argument, got 0',
  ])
  expect(await runProgram('(vector-range 0 10 0)')).toEqual([
    'Runtime error: (vector-range) "step" argument must be non-zero',
  ])
})

test('range-errors', async () => {
  expect(await runProgram('(range)')).toEqual([
    'Runtime error: (range) Arity mismatch in function call: expected at least 1 argument, got 0',
  ])
  expect(await runProgram('(range 0 10 0)')).toEqual([
    'Runtime error: (range) "step" argument must be non-zero',
  ])
})

////////////////////////////////////////////////////////////////////////////////
// Higher-order functions (reimplemented in Scamper, #248)
//
// These used to be JS primitives that invoked their function argument via
// L.callScamperFn; they are now defined in prelude.scm. Each suite below
// covers the base case (empty input), standard cases, and corner cases.

test('map', async () => {
  expect(
    await runProgram(`
(map (lambda (x) (* x x)) (list 1 2 3 4))
(map (lambda (x) (* x x)) (list))
(map (lambda (x) (+ x 1)) (list 5))
(map (lambda (x) x) (list 1 2 3))
(map + (list 1 2 3) (list 10 20 30))
(map (lambda (a b c) (+ a b c)) (list 1 2) (list 3 4) (list 5 6))
(map +)
`),
  ).toEqual([
    '(list 1 4 9 16)',
    'null',
    '(list 6)',
    '(list 1 2 3)',
    '(list 11 22 33)',
    '(list 9 12)',
    'null',
  ])
})

test('map-length-mismatch', async () => {
  expect(await runProgram('(map + (list 1 2) (list 3))')).toEqual([
    'Runtime error: (error) map: all lists must have the same length',
  ])
})

test('filter', async () => {
  expect(
    await runProgram(`
(filter even? (list 1 2 3 4 5 6))
(filter even? (list))
(filter even? (list 1 3 5))
(filter even? (list 2 4 6))
(filter odd? (list 4))
(filter odd? (list 3))
(filter (lambda (s) (> (string-length s) 2)) (list "a" "abc" "ab" "abcd"))
`),
  ).toEqual([
    '(list 2 4 6)',
    'null',
    'null',
    '(list 2 4 6)',
    'null',
    '(list 3)',
    '(list "abc" "abcd")',
  ])
})

// andmap/ormap (#667) wear Racket's names but deliberately not Racket's
// results: Racket's `ormap` hands back the first true *value* and `andmap` the
// last one, and Scamper has no truthiness, so such an answer could not then be
// used as a guard -- `(if (ormap f l) ...)` would raise. Both return booleans.
test('andmap', async () => {
  expect(
    await runProgram(`
(andmap even? (list 2 4 6))
(andmap even? (list 2 3 4))
(andmap even? (list))
(andmap even? (list 2))
(andmap even? (list 3))
(andmap (lambda (s) (> (string-length s) 2)) (list "abc" "abcd"))
(andmap < (list 1 2 3) (list 2 3 4))
(andmap < (list 1 2 3) (list 2 3 3))
(andmap (lambda (a b c) (< a b c)) (list 1 2) (list 3 4) (list 5 6))
(andmap even?)
`),
  ).toEqual([
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#t',
    // With no lists at all there is nothing to disagree, so the answer is
    // vacuously true -- the same reasoning that makes `(map f)` null.
    '#t',
  ])
})

test('ormap', async () => {
  expect(
    await runProgram(`
(ormap even? (list 1 3 4))
(ormap even? (list 1 3 5))
(ormap even? (list))
(ormap even? (list 2))
(ormap even? (list 3))
(ormap (lambda (s) (> (string-length s) 2)) (list "a" "ab" "abc"))
(ormap < (list 3 2) (list 1 4))
(ormap < (list 3 2) (list 1 1))
(ormap even?)
`),
  ).toEqual([
    '#t',
    '#f',
    '#f',
    '#t',
    '#f',
    '#t',
    '#t',
    '#f',
    '#f',
  ])
})

// Stopping early is a promise, not an optimisation, so it is pinned by a list
// whose later element would raise if it were reached: `>` and `<` on a string
// are errors, and the answer is settled before the walk gets there.
test('andmap-ormap-stop-early', async () => {
  expect(
    await runProgram(`
(ormap (lambda (x) (> x 0)) (list 1 "nope"))
(andmap (lambda (x) (< x 0)) (list 1 "nope"))
`),
  ).toEqual([
    '#t',
    '#f',
  ])
})

test('andmap-length-mismatch', async () => {
  expect(await runProgram('(andmap < (list 1 2) (list 3))')).toEqual([
    'Runtime error: (error) andmap: all lists must have the same length',
  ])
  expect(await runProgram('(ormap < (list 5 6) (list 1))')).toEqual([
    'Runtime error: (error) ormap: all lists must have the same length',
  ])
  // The mismatch is only noticed if the walk reaches the end of the short
  // list. Here the first pair settles the answer, so it never does and no
  // error is reported -- Racket checks the lengths up front, and this is the
  // price of stopping early.
  expect(await runProgram('(andmap < (list 5) (list 1 2))')).toEqual(['#f'])
  // And `f` runs before the walk finds a mismatch, so its error comes first.
  expect(
    await runProgram('(map (lambda (x y) (error "called")) (list 1 2) (list 1))'),
  ).toEqual(['Runtime error: (error) called'])
})

// map, andmap and ormap given one list skip the walk over several (#787). Each
// call here runs both ways -- through the function, and through its multi-list
// worker given a list of that one list -- and the two must agree.
test('one-list path agrees with the multi-list walk', async () => {
  const pairs = [
    ['(map (lambda (x) (* x x)) L)', '(map-onto (lambda (x) (* x x)) (list L) null)'],
    ['(andmap even? L)', '(andmap-lists even? (list L))'],
    ['(ormap even? L)', '(ormap-lists even? (list L))'],
  ]
  const lists = ['(list)', '(list 2)', '(list 3)', '(list 2 4 5)', '(list 1 3 4)']
  for (const [fast, general] of pairs) {
    for (const l of lists) {
      expect(await runProgram(fast.replace('L', l)), `${fast} on ${l}`).toEqual(
        await runProgram(general.replace('L', l)),
      )
    }
  }
  // A callback that raises, or answers something other than a boolean.
  for (const [fast, general] of [
    ['(map car (list 1))', '(map-onto car (list (list 1)) null)'],
    ['(andmap (lambda (x) 5) (list 1))', '(andmap-lists (lambda (x) 5) (list (list 1)))'],
    ['(ormap (lambda (x) 5) (list 1))', '(ormap-lists (lambda (x) 5) (list (list 1)))'],
  ]) {
    const errors = await runProgram(fast)
    expect(errors[0]).toMatch(/^Runtime error/)
    expect(errors, fast).toEqual(await runProgram(general))
  }
})

test('fold', async () => {
  expect(
    await runProgram(`
(fold + 0 (list 1 2 3 4 5))
(fold + 0 (list))
(fold - 100 (list 1 2 3))
(fold (lambda (acc x) (cons x acc)) null (list 1 2 3))
(fold (lambda (acc x) (+ acc 1)) 0 (list 5 5 5 5))
`),
  ).toEqual([
    '15',
    '0',
    '94',
    '(list 3 2 1)',
    '4',
  ])
})

test('reduce', async () => {
  expect(
    await runProgram(`
(reduce + (list 1 2 3 4 5))
(reduce + (list 42))
(reduce - (list 10 1 2 3))
(reduce max (list 3 1 4 1 5 9 2 6))
`),
  ).toEqual([
    '15',
    '42',
    '4',
    '9',
  ])
})

test('fold-left', async () => {
  // fold-left's combiner takes the element first and the accumulator second
  // (SRFI-1 fold), the opposite of fold's argument order.
  expect(
    await runProgram(`
(fold-left + 0 (list 1 2 3 4 5))
(fold-left + 0 (list))
(fold-left - 0 (list 1 2 3 4 5))
(fold-left cons null (list 1 2 3))
(fold-left (lambda (x acc) (+ x acc)) 0 (list 1 2 3))
`),
  ).toEqual([
    '15',
    // base case: empty list returns the initial value
    '0',
    // element-first combiner: (- 5 (- 4 (- 3 (- 2 (- 1 0))))) = 3
    '3',
    // (cons elem acc) reverses the list
    '(list 3 2 1)',
    '6',
  ])
})

test('reduce-left', async () => {
  // reduce-left seeds fold with the list's first element, so its combiner takes
  // the accumulated value first and the current element second, and the list is
  // combined from the left -- the direction its name promises (#712).
  expect(
    await runProgram(`
(reduce-left + (list 1 2 3 4 5))
(reduce-left + (list 42))
(reduce-left - (list 1 2 3))
(reduce-left max (list 3 1 4 1 5 9 2 6))
(equal? (reduce-left - (list 10 3 2)) (fold - 10 (list 3 2)))
(reduce - (list 1 2 3))
(reduce-left + (list))
`),
  ).toEqual([
    '15',
    // a singleton list accumulates to its only element
    '42',
    // accumulator-first combiner: (- (- 1 2) 3) = -4
    '-4',
    '9',
    // reduce-left f l is fold f (car l) (cdr l), by definition
    '#t',
    // `reduce` agrees with it now (#712); `fold-left` is the one that crosses,
    // so reduce-left is no longer fold-left seeded with the first element. See
    // the "Folds: a warning" table in docs/DIFFERENCES.md.
    '-4',
    // the empty list has no first element to start from
    'Runtime error: (reduce-left) car: expected a pair or a non-empty list',
  ])
})

test('fold-right', async () => {
  expect(
    await runProgram(`
(fold-right + 0 (list 1 2 3 4 5))
(fold-right + 0 (list))
(fold-right - 5 (list 10 9 8 7 6))
(fold-right cons null (list 1 2 3))
(fold-right (lambda (x acc) (cons (* x 2) acc)) null (list 1 2 3))
`),
  ).toEqual([
    '15',
    '0',
    '3',
    '(list 1 2 3)',
    '(list 2 4 6)',
  ])
})

test('reduce-right', async () => {
  expect(
    await runProgram(`
(reduce-right + (list 1 2 3 4 5))
(reduce-right + (list 42))
(reduce-right - (list 10 9 8 7 6 5))
(reduce-right - (list 1 2 3))
`),
  ).toEqual([
    '15',
    '42',
    '3',
    '2',
  ])
})

test('tally', async () => {
  expect(
    await runProgram(`
(tally (list 1 2 3 4 5) even?)
(tally null even?)
(tally (list 2 4 6) even?)
(tally (list 1 3 5) even?)
(tally (list "a" "abc" "ab") (lambda (s) (> (string-length s) 1)))
`),
  ).toEqual([
    '2',
    '0',
    // every element passes
    '3',
    // no element passes
    '0',
    '2',
  ])
})

test('tally-value', async () => {
  expect(
    await runProgram(`
(tally-value (list "a" "b" "a") "a")
(tally-value (list "a" "b" "a") "c")
(tally-value null "a")
(tally-value (list (list 1) (list 1) (list 2)) (list 1))
(equal? (tally-value (list 1 2 1 3 1) 1) (tally (list 1 2 1 3 1) (lambda (x) (equal? x 1))))
`),
  ).toEqual([
    '2',
    // an absent value is counted zero times
    '0',
    '0',
    // the comparison is structural, so equal lists count even though they are
    // not the same object
    '2',
    // tally-value is tally with an equal? test
    '#t',
  ])
})

test('vector-map', async () => {
  expect(
    await runProgram(`
(vector-map (lambda (x) (* x x)) (vector 1 2 3 4))
(vector-map (lambda (x) (+ x 1)) (vector))
(vector-map (lambda (x) (* x 2)) (vector 5))
(vector-map + (vector 1 2 3) (vector 10 20 30))
(vector-map +)
`),
  ).toEqual([
    '(vector 1 4 9 16)',
    '(vector)',
    '(vector 10)',
    '(vector 11 22 33)',
    '(vector)',
  ])
})

test('vector-map-length-mismatch', async () => {
  expect(await runProgram('(vector-map + (vector 1 2) (vector 3))')).toEqual([
    'Runtime error: (error) map: all lists must have the same length',
  ])
})

test('vector-map!', async () => {
  expect(
    await runProgram(`
(define v1 (vector 1 2 3 4))
(vector-map! (lambda (x) (* x x)) v1)
v1
(define v2 (vector))
(vector-map! (lambda (x) (+ x 1)) v2)
v2
(define v3 (vector 10))
(vector-map! (lambda (x) (- x)) v3)
v3
`),
  ).toEqual([
    'void',
    '(vector 1 4 9 16)',
    'void',
    '(vector)',
    'void',
    '(vector -10)',
  ])
})

test('vector-for-each', async () => {
  // vector-for-each runs f purely for its side effects, in order.
  expect(
    await runProgram(`
(define total (ref 0))
(vector-for-each (lambda (x) (ref-set! total (+ (deref total) x))) (vector 1 2 3 4))
(deref total)
(define calls (ref 0))
(vector-for-each (lambda (x) (ref-set! calls (+ (deref calls) 1))) (vector))
(deref calls)
(define seen (ref null))
(vector-for-each (lambda (x) (ref-set! seen (cons x (deref seen)))) (vector 1 2 3))
(deref seen)
`),
  ).toEqual([
    'void',
    '10',
    'void',
    '0',
    'void',
    '(list 3 2 1)',
  ])
})

test('for-range', async () => {
  expect(
    await runProgram(`
(define asc (ref null))
(for-range (lambda (i) (ref-set! asc (cons i (deref asc)))) 0 5)
(deref asc)
(define desc (ref null))
(for-range (lambda (i) (ref-set! desc (cons i (deref desc)))) 5 0)
(deref desc)
(define empty (ref null))
(for-range (lambda (i) (ref-set! empty (cons i (deref empty)))) 3 3)
(deref empty)
`),
  ).toEqual([
    // ascending [0, 5): visits 0 1 2 3 4
    'void',
    '(list 4 3 2 1 0)',
    // descending [5, 0): visits 5 4 3 2 1
    'void',
    '(list 1 2 3 4 5)',
    // empty range: no visits
    'void',
    'null',
  ])
})

test('vector-filter', async () => {
  expect(
    await runProgram(`
(vector-filter even? (vector 1 2 3 4 5 6))
(vector-filter even? (vector))
(vector-filter even? (vector 1 3 5))
(vector-filter even? (vector 2 4))
(vector-filter (lambda (x) (> x 3)) (vector 5 1 4 2 3))
`),
  ).toEqual([
    '(vector 2 4 6)',
    '(vector)',
    '(vector)',
    '(vector 2 4)',
    '(vector 5 4)',
  ])
})

test('with-handler-call', async () => {
  // No error is raised, so the handler is never invoked; with-handler returns
  // the thunk's result: (+ 1 2 3).
  expect(await runProgram('(with-handler + (lambda () (+ 1 2 3)))')).toEqual(['6'])
})

// #103: for-range takes its procedure first, like every other higher-order
// function in the library (map, filter, fold, vector-map, vector-for-each,
// string-map). It was the lone exception with the procedure last.
test('for-range takes its procedure first, and vector-for-each still drives it', async () => {
  expect(
    await runProgram(`
(define acc (ref null))
(for-range (lambda (i) (ref-set! acc (cons i (deref acc)))) 0 4)
(deref acc)
(define acc2 (ref null))
(vector-for-each (lambda (x) (ref-set! acc2 (cons x (deref acc2)))) (vector 7 8))
(deref acc2)
`),
  ).toEqual(['void', '(list 3 2 1 0)', 'void', '(list 8 7)'])
})

// #103: vector-filter returns a vector, and said so only after its docstring
// was corrected -- it had declared `-> list?`.
test('vector-filter returns a vector', async () => {
  expect(
    await runProgram(`
(vector-filter even? (vector 1 2 3 4))
(vector? (vector-filter even? (vector 1 2)))
(vector-filter even? (vector))
`),
  ).toEqual(['(vector 2 4)', '#t', '(vector)'])
})

// vector-copy (#749), Racket's, with its optional range: (vector-copy v),
// (vector-copy v start) and (vector-copy v start end). The bounds are
// Racket's too -- 0 <= start <= end <= (vector-length v) -- because
// Array.prototype.slice honours none of them and would answer a plausible
// vector for a miscomputed pair of indices (substring's shape, #645).
test('vector-copy', async () => {
  expect(
    await runProgram(`
(vector-copy (vector 1 2 3))
(vector-copy (vector))
(vector-copy (vector 1 2 3 4 5) 2)
(vector-copy (vector 1 2 3 4 5) 0)
(vector-copy (vector 1 2 3 4 5) 5)
(vector-copy (vector 1 2 3 4 5) 1 3)
(vector-copy (vector 1 2 3 4 5) 2 2)
(vector-copy (vector 1 2 3 4 5) 0 5)
(vector? (vector-copy (vector 1 2)))
`),
  ).toEqual([
    // the whole vector
    '(vector 1 2 3)',
    '(vector)',
    // from start to the end
    '(vector 3 4 5)',
    '(vector 1 2 3 4 5)',
    // start at the length is the empty vector, not an error
    '(vector)',
    // a bounded range, end exclusive
    '(vector 2 3)',
    // an empty range
    '(vector)',
    '(vector 1 2 3 4 5)',
    '#t',
  ])
})

// The property the procedure exists for: a copy is a separate vector, so
// vector-set! on either one leaves the other alone. (`equal?` compares
// structurally and `eqv?` asks the sharper question of identity -- see
// equal?'s docstring.)
test('vector-copy copies', async () => {
  expect(
    await runProgram(`
(define v (vector 1 2 3))
(define w (vector-copy v))
(vector-set! w 0 99)
v
w
(equal? v (vector-copy v))
(eqv? v (vector-copy v))
(eqv? v v)
(define part (vector-copy v 1 3))
(vector-fill! part 0)
v
part
`),
  ).toEqual([
    'void',
    // the original is untouched
    '(vector 1 2 3)',
    '(vector 99 2 3)',
    // equal in structure, but not the same vector
    '#t',
    '#f',
    '#t',
    'void',
    '(vector 1 2 3)',
    '(vector 0 0)',
  ])
})

// ...and the other half of what the docstring claims: the copy is shallow, so
// a mutable *element* is still shared. Asserted because the docstring used to
// promise that mutating one left the other alone, full stop, which slice does
// not give -- it copies the spine only.
test('vector-copy is shallow: a mutable element is shared', async () => {
  expect(
    await runProgram(`
(define v (vector (vector 1 2) (ref 0)))
(define w (vector-copy v))
(eqv? v w)
(eqv? (vector-ref v 0) (vector-ref w 0))
(vector-set! (vector-ref w 0) 0 99)
(ref-set! (vector-ref w 1) 42)
v
(vector-set! w 0 "replaced")
v
w
`),
  ).toEqual([
    // the spine is copied, so the two vectors are not the same vector
    '#f',
    // but the elements are the same values
    '#t',
    'void',
    'void',
    // so mutating an element through the copy is visible through the original
    '(vector (vector 99 2) (ref 42))',
    'void',
    // replacing a *slot* of the copy, though, is not
    '(vector (vector 99 2) (ref 42))',
    '(vector "replaced" (ref 42))',
  ])
})

test('vector-copy-errors', async () => {
  expect(
    await runProgram(`
(vector-copy (vector 1 2 3) 4)
(vector-copy (vector 1 2 3) 0 4)
(vector-copy (vector 1 2 3) 2 1)
(vector-copy (vector 1 2 3) -1)
(vector-copy (list 1 2 3))
(vector-copy "abc")
(vector-copy (vector 1 2 3) "1")
(vector-copy (vector 1 2 3) 1.5)
(vector-copy (vector 1 2 3) 0 "2")
(vector-copy (vector 1 2 3) 0 1 2)
`),
  ).toEqual([
    // the range is checked against the vector, in substring's words
    'Runtime error: (vector-copy) vector-copy: start index 4 out of bounds of vector',
    'Runtime error: (vector-copy) vector-copy: end index 4 out of bounds of vector',
    'Runtime error: (vector-copy) vector-copy: start index 2 is greater than end index 1',
    'Runtime error: (vector-copy) vector-copy: start index -1 out of bounds of vector',
    // and the contract checks the types, a string included -- the one a
    // vector's natives used to accept, since it answers .length too (#553)
    'Runtime error: (vector-copy) expected a vector as the first argument, received list',
    'Runtime error: (vector-copy) expected a vector as the first argument, received string',
    'Runtime error: (vector-copy) expected an integer as the second argument, received string',
    'Runtime error: (vector-copy) expected an integer as the second argument, received floating point number',
    'Runtime error: (vector-copy) expected an integer as the third argument, received string',
    // the optionals raise the ceiling, they do not remove it
    'Runtime error: (vector-copy) Arity mismatch in function call: expected at most 3 arguments, got 4',
  ])
})

// Maps: the operations over what a `{ ... }` literal produces (#103). These are
// functional -- hash-set/hash-remove return a new map and leave the original
// alone -- which is the property most of these tests are really about.
describe('maps', () => {
  test('hash? distinguishes maps from other aggregates', async () => {
    expect(
      await runProgram(`
(hash? {"a" 1})
(hash? {})
(hash? (list 1 2))
(hash? (vector 1 2))
(hash? (pair 1 2))
(hash? "a")
`),
    ).toEqual(['#t', '#t', '#f', '#f', '#f', '#f'])
  })

  test('hash-ref reads a key, and errors when it is absent', async () => {
    expect(
      await runProgram(`
(hash-ref {"a" 1 "b" 2} "b")
(hash-ref {"a" 1} "z")
`),
    ).toEqual(['2', 'Runtime error: (hash-ref) hash-ref: no value for key "z"'])
  })

  test('hash-ref-or supplies a default instead of erroring', async () => {
    expect(
      await runProgram(`
(hash-ref-or {"a" 1} "a" "none")
(hash-ref-or {"a" 1} "z" "none")
(hash-ref-or {} "z" 0)
`),
    ).toEqual(['1', '"none"', '0'])
  })

  test('hash-has-key?', async () => {
    expect(
      await runProgram(`
(hash-has-key? {"a" 1} "a")
(hash-has-key? {"a" 1} "z")
(hash-has-key? {} "a")
`),
    ).toEqual(['#t', '#f', '#f'])
  })

  test('hash-set returns a new map and leaves the original alone', async () => {
    expect(
      await runProgram(`
(define m {"a" 1})
(hash-set m "b" 2)
m
(hash-set m "a" 99)
m
`),
    ).toEqual([
      '{"a" 1 "b" 2}',
      '{"a" 1}',
      '{"a" 99}',
      '{"a" 1}',
    ])
  })

  test('hash-set! mutates in place, where hash-set does not', async () => {
    expect(
      await runProgram(`
(define m {"a" 1})
(define alias m)
(hash-set! m "b" 2)
m
alias
`),
    ).toEqual(['void', '{"a" 1 "b" 2}', '{"a" 1 "b" 2}'])
  })

  test('hash-set! overwrites an existing key and rejects a non-string one', async () => {
    expect(
      await runProgram(`
(define m {"a" 1})
(hash-set! m "a" 99)
m
(hash-set! m 5 0)
`),
    ).toEqual([
      'void',
      '{"a" 99}',
      'Runtime error: (hash-set!) expected a string as the second argument, received number',
    ])
  })

  test('hash-remove returns a new map, and removing an absent key is not an error', async () => {
    expect(
      await runProgram(`
(define m {"a" 1 "b" 2})
(hash-remove m "a")
m
(hash-remove m "z")
(hash-remove {} "a")
`),
    ).toEqual([
      '{"b" 2}',
      '{"a" 1 "b" 2}',
      '{"a" 1 "b" 2}',
      '{}',
    ])
  })

  test('hash-count, hash-keys, and hash-values agree', async () => {
    expect(
      await runProgram(`
(hash-count {"a" 1 "b" 2})
(hash-count {})
(hash-keys {"a" 1 "b" 2})
(hash-values {"a" 1 "b" 2})
(hash-keys {})
`),
    ).toEqual(['2', '0', '(list "a" "b")', '(list 1 2)', 'null'])
  })

  test('hash->list and list->hash round-trip', async () => {
    expect(
      await runProgram(`
(hash->list {"a" 1 "b" 2})
(list->hash (list (pair "x" 1) (pair "y" 2)))
(equal? (list->hash (hash->list {"a" 1 "b" 2})) {"a" 1 "b" 2})
(list->hash null)
`),
    ).toEqual([
      '(list (pair "a" 1) (pair "b" 2))',
      '{"x" 1 "y" 2}',
      '#t',
      '{}',
    ])
  })

  test('a later duplicate key wins in list->hash, as in the literal', async () => {
    expect(await runProgram('(list->hash (list (pair "a" 1) (pair "a" 2)))')).toEqual([
      '{"a" 2}',
    ])
  })

  test('maps compare structurally regardless of how they were built', async () => {
    expect(
      await runProgram(`
(equal? (hash-set {"a" 1} "b" 2) {"a" 1 "b" 2})
(equal? (hash-set {"a" 1} "b" 2) {"b" 2 "a" 1})
(equal? (hash-remove {"a" 1 "b" 2} "b") {"a" 1})
`),
    ).toEqual(['#t', '#t', '#t'])
  })

  test('non-string keys and non-map arguments are rejected by contracts', async () => {
    expect(
      await runProgram(`
(hash-ref {"a" 1} 5)
(hash-set {"a" 1} 5 0)
(hash-ref (list 1 2) "a")
(list->hash (list 5))
`),
    ).toEqual([
      'Runtime error: (hash-ref) expected a string as the second argument, received number',
      'Runtime error: (hash-set) expected a string as the second argument, received number',
      'Runtime error: (hash-ref) expected a hash as the first argument, received list',
      'Runtime error: (list->hash) list->hash: expected a list of pairs, but the list contains number',
    ])
  })
})

// #837
test('value->string writes all of a long value, and one with no code of its own', async () => {
  const long = `(list ${'12345 '.repeat(100).trim()})`
  expect(
    await runProgram(`
(value->string ${long})
(value->string car)
(define v (vector 1 2))
(vector-set! v 0 v)
(value->string v)
`),
  ).toEqual([`"${long}"`, '"[Function: car]"', 'void', '"(vector [circular] 2)"'])
})

test('value->string writes a value as code', async () => {
  expect(
    await runProgram(`
(value->string 5)
(value->string "a")
(value->string (list 1 "a" #t))
(string-append "The list is " (value->string (list 1 2)) ".")
`),
  ).toEqual(['"5"', '"\\"a\\""', '"(list 1 \\"a\\" #t)"', '"The list is (list 1 2)."'])
})
