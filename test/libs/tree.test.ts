import { describe, expect, test } from 'vitest'
import { runProgram } from './harness.js'

/** The management tree of the CSC 151 reading on trees. */
const MANAGEMENT = `
  (import tree)
  (define management-tree
    (binary-tree "Board"
      (empty-tree)
      (binary-tree "CEO"
        (binary-tree "Head of Engineering"
          (leaf "Software Developer")
          (leaf "Tester"))
        (binary-tree "Head of Legal"
          (empty-tree)
          (leaf "Lawyer")))))
`

/** Runs `exprs` after importing the library, one output per expression. */
const run = (exprs: string) => runProgram(`(import tree)\n${exprs}`)

describe('making trees', () => {
  test('a tree prints as the calls that make it', async () => {
    expect(await run(`
      (leaf)
      (empty-tree)
      (leaf 5)
      (node (leaf 1) (leaf) 2)
      (binary-tree 2 (leaf 1) (leaf))
    `)).toEqual([
      '(leaf)',
      '(leaf)',
      '(node (leaf) (leaf) 5)',
      '(node (node (leaf) (leaf) 1) (leaf) 2)',
      '(node (node (leaf) (leaf) 1) (leaf) 2)',
    ])
  })

  test('leaf works as a procedure of one argument', async () => {
    expect(await run('(map binary-tree-top (map leaf (list 1 2)))'))
      .toEqual(['(list 1 2)'])
  })

  test('trees with the same shape and values are equal', async () => {
    expect(await run(`
      (equal? (leaf 3) (node (leaf) (leaf) 3))
      (equal? (leaf) (empty-tree))
      (equal? (leaf 3) (leaf 4))
    `)).toEqual(['#t', '#t', '#f'])
  })
})

describe('kinds of tree', () => {
  test.each([
    // value, binary-tree?, leaf?, empty-tree?, node?
    ['(leaf)', '#t', '#t', '#t', '#f'],
    ['(leaf 5)', '#t', '#f', '#f', '#t'],
    ['(node (leaf) (leaf) 5)', '#t', '#f', '#f', '#t'],
    ['null', '#f', '#f', '#f', '#f'],
    ['(list 1 (leaf) (leaf))', '#f', '#f', '#f', '#f'],
  ])('%s', async (value, ...answers) => {
    expect(await run(
      ['binary-tree?', 'leaf?', 'empty-tree?', 'node?']
        .map((p) => `(${p} ${value})`)
        .join('\n'),
    )).toEqual(answers)
  })
})

describe('taking trees apart', () => {
  test('the parts of a node, under each of their names', async () => {
    const parts = await runProgram(`${MANAGEMENT}
      (define ceo (binary-tree-right management-tree))
      (map (lambda (top) (top ceo)) (list node-value binary-tree-top bt/t))
      (map (lambda (left) (binary-tree-top (left ceo))) (list node-left binary-tree-left bt/l))
      (map (lambda (right) (binary-tree-top (right ceo))) (list node-right binary-tree-right bt/r))
    `)
    expect(parts).toEqual([
      '(list "CEO" "CEO" "CEO")',
      '(list "Head of Engineering" "Head of Engineering" "Head of Engineering")',
      '(list "Head of Legal" "Head of Legal" "Head of Legal")',
    ])
  })

  test('the example of the reading', async () => {
    expect(await runProgram(`${MANAGEMENT}
      (bt/tlr management-tree)
    `)).toEqual(['"Head of Engineering"'])
  })

  // Each letter picks a part, from right to left, so a name says what it does.
  const letters = ['t', 'l', 'r']
  const long = ['l', 'r'].flatMap((a) => [
    ...letters.map((first) => first + a),
    ...['l', 'r'].flatMap((b) => letters.map((first) => first + b + a)),
  ])
  test('there are eighteen of the longer bt/ names', () => {
    expect(new Set(long).size).toBe(18)
  })

  test.each(long)('bt/%s', async (name) => {
    const byHand = Array.from(name).reduceRight((t, part) => `(bt/${part} ${t})`, 'full')
    expect(await run(`
      ; Every value says where it is, so no two parts are alike.
      (define build
        (lambda (path depth)
          (if (= depth 0)
              (leaf)
              (node (build (string-append path "l") (- depth 1))
                    (build (string-append path "r") (- depth 1))
                    path))))
      (define full (build "" 4))
      (equal? (bt/${name} full) ${byHand})
      ${name.startsWith('t') ? `(bt/${name} full)` : `(bt/t (bt/${name} full))`}
    `)).toEqual([
      '#t',
      `"${Array.from(name.replace('t', '')).reverse().join('')}"`,
    ])
  })

  test('match tells the empty tree from a node', async () => {
    expect(await runProgram(`${MANAGEMENT}
      (define size
        (lambda (t)
          (match t
            [(leaf) 0]
            [(node l r _) (+ 1 (size l) (size r))])))
      (size management-tree)
      (size (leaf 5))
    `)).toEqual(['7', '1'])
  })
})

describe('mistakes', () => {
  test.each([
    ['(node 1 (leaf) "x")', '(node) expected a binary-tree as the first argument, received 1'],
    ['(binary-tree "x" (leaf) null)', '(binary-tree) expected a binary-tree as the third argument, received null'],
    ['(binary-tree-top (leaf))', '(binary-tree-top) expected a node as the first argument, received (leaf)'],
    ['(bt/l 5)', '(bt/l) expected a node as the first argument, received 5'],
    ['(bt/tl (leaf 5))', '(node-value) Accessor function expects a node, received (leaf)'],
    ['(bt/tlr (leaf 5))', '(node-left) Accessor function expects a node, received (leaf)'],
    ['(leaf 1 2)', 'expected at most 1 argument, received 2'],
  ])('%s', async (call, message) => {
    const [error] = await run(call)
    expect(error).toContain(message)
  })
})
