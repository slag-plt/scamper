import { readFileSync, readdirSync } from 'fs'
import { join, resolve } from 'path'
import { describe, expect, test } from 'vitest'
import { repairBrackets, statementKeywords } from '../../src/scheme/repair'

const root = resolve(__dirname, '../..')

const repair = (src: string) =>
  repairBrackets(src)
    .map((s) => s.text)
    .join('')
const repairs = (src: string) => repairBrackets(src).flatMap((s) => s.repairs)
const messages = (src: string) => repairs(src).map((r) => r.message)

describe('repairBrackets', () => {
  test('closes a definition before the next one', () => {
    expect(repair('(define f (lambda (n) (* n n))\n(define g 5)')).toBe(
      '(define f (lambda (n) (* n n))\n)\n(define g 5)',
    )
    expect(repairBrackets('(f (g\n; doc\n(define h 5)').map((s) => s.text)).toEqual([
      '(f (g\n))\n',
      '; doc\n(define h 5)',
    ])
  })

  test('closes every kind of bracket, innermost first', () => {
    expect(repair('(f [1 {"a" 2')).toBe('(f [1 {"a" 2\n}])')
  })

  test('closes the inner form when an outer bracket is closed', () => {
    expect(repair('(let ([x (* n 2]) x)')).toBe('(let ([x (* n 2)]) x)')
  })

  test('blanks a closing bracket with nothing to close', () => {
    expect(repair('(f 1))\n(g 2]')).toBe('(f 1) \n(g 2 \n)')
  })

  test('closes an unfinished string at the end of its line', () => {
    expect(repair('(define s "hello)  \n(define g "x")')).toBe(
      '(define s "hello)"  \n)\n(define g "x")',
    )
  })

  test('blames the quote that is missing its partner, not the last one', () => {
    const src = '(define s "hello)\n(f "a" "b")\n(g "c")'
    expect(repair(src)).toBe('(define s "hello)"\n(f "a" "b")\n(g "c")\n)')
    expect(repairs(src)).toContainEqual({
      message: 'This string is never closed.',
      from: 10,
      to: 11,
    })
    // A string may span lines, if the quotes do pair up.
    expect(repair('(f "a\nb" (g)')).toBe('(f "a\nb" (g)\n)')
  })

  test('closes a string that ends in a backslash', () => {
    // On its own, the backslash would make the added quote part of the string.
    expect(repair('(f "a\\\n(define g 5)')).toBe('(f "a\\\\"\n)\n(define g 5)')
    expect(repair('(f "a\\\\\n(define g 5)')).toBe('(f "a\\\\"\n)\n(define g 5)')
  })

  test('leaves the comments above the next statement to it', () => {
    expect(repair('(define f (g\n\n; one\n;;; two\n(define h 5)')).toBe(
      '(define f (g\n\n))\n; one\n;;; two\n(define h 5)',
    )
  })

  test('does not close a form inside a comment', () => {
    expect(repair('(f 1 ; note')).toBe('(f 1 ; note\n)')
    expect(repair('(f 1 ; note\n(define g 5)')).toBe('(f 1 ; note\n)\n(define g 5)')
  })

  test('is not misled by brackets that are not brackets', () => {
    const src = '(f "(" #\\; "\\")" ; (((\n)'
    expect(repair(src)).toBe(src)
    expect(repairs(src)).toEqual([])
  })

  test('confines a mistake to its own definition, whatever keyword is next', () => {
    for (const keyword of statementKeywords) {
      expect(repair(`(f (g\n(${keyword} x y)`)).toBe(`(f (g\n))\n(${keyword} x y)`)
    }
    // Not a keyword, only a name that begins with one.
    expect(repair('(f (g\n(defined x)')).toBe('(f (g\n(defined x)\n))')
  })

  test('says what is wrong at the bracket to blame', () => {
    expect(repairs('(f 1) (g (h 2')).toEqual([
      {
        message: 'This "(" is never closed: 2 closing brackets are missing.',
        from: 6,
        to: 7,
      },
    ])
    expect(messages('(f 1')).toEqual(['This "(" is never closed.'])
    expect(messages('(f 1))')).toEqual(['This ")" does not close anything.'])
    expect(messages('"abc')).toEqual(['This string is never closed.'])
  })

  test('maps every offset back to the character it came from', () => {
    const src = '(define a (f "x)\n;;; doc\n(define b (g 1]))) (h\n(define c 3)'
    let last = 0
    for (const { text, toSource } of repairBrackets(src)) {
      for (let i = 0; i < text.length; i++) {
        const at = toSource(i)
        expect(at).toBeGreaterThanOrEqual(last)
        last = at
      }
      for (const word of ['define a', '"x', ';;; doc', 'define b', '(h', '3)']) {
        if (text.includes(word)) {
          expect(toSource(text.indexOf(word))).toBe(src.indexOf(word))
        }
      }
    }
    expect(last).toBe(src.length - 1)
  })

  test('gives the extent of each outermost form', () => {
    const src = '(f 1) x (g (h 2)\n(define a 5)'
    const forms = repairBrackets(src).flatMap((s) => s.forms)
    expect(forms.map((f) => src.slice(f.from, f.to))).toEqual([
      '(f 1)',
      '(g (h 2)\n',
      '(define a 5)',
    ])
  })

  test('takes time in proportion to the size of the program', () => {
    // Each of these took seconds at this size when it was quadratic.
    const lines = 8000
    for (const line of ['; (f 1)\n', '"a\\"\n', '(f "\n', ')\n', '(define f (\n']) {
      const start = performance.now()
      repairBrackets(line.repeat(lines) + '(')
      expect(performance.now() - start, line).toBeLessThan(1000)
    }
  })

  test('changes nothing in a program that is already balanced', () => {
    const files = ['samples', 'src/lib', 'gradescope'].flatMap((dir) =>
      readdirSync(join(root, dir))
        .filter((f) => f.endsWith('.scm'))
        .map((f) => join(root, dir, f)),
    )
    expect(files.length).toBeGreaterThan(10)
    for (const file of files) {
      const src = readFileSync(file, 'utf-8')
      expect(repair(src), file).toBe(src)
      expect(repairs(src), file).toEqual([])
    }
  })
})

test('the statement keywords are those of the grammar', () => {
  const grammar = readFileSync(join(root, 'src/scheme/syntax.grammar'), 'utf-8')
  const rule = /^statement \{\n(.*?)^\}/ms.exec(grammar)?.[1] ?? ''
  const keywords = [...rule.matchAll(/kw<"([^"]+)">/g)].map((m) => m[1])
  expect(keywords.sort()).toEqual([...statementKeywords].sort())
})
