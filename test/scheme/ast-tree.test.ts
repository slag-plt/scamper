import { describe, expect, test } from 'vitest'
import { tokenizeAndParse } from '../../src/scheme'
import {
  buildAstTree,
  describeAstTree,
  type AstTreeNode,
} from '../../src/scheme/ast-tree'

/** The tree of `src`, which must parse. */
function treeOf(src: string): AstTreeNode[] {
  const { program, diagnostics } = tokenizeAndParse(src)
  expect(diagnostics).toEqual([])
  if (program === undefined) throw new Error(`did not parse: ${src}`)
  return buildAstTree(program, src)
}

/** The tree drawn as indented labels, for comparing whole shapes at once. */
function outline(nodes: AstTreeNode[], depth = 0): string[] {
  return nodes.flatMap((n) => [
    `${'  '.repeat(depth)}${n.label}`,
    ...outline(n.children, depth + 1),
  ])
}

/** The text of the source a node covers. */
const sourceOf = (src: string, n: AstTreeNode): string =>
  src.slice(n.range.begin.idx, n.range.end.idx + 1)

const SQUARE = '(define square (lambda (x) (* x x)))'

describe('buildAstTree', () => {
  test('a definition', () => {
    expect(outline(treeOf(SQUARE))).toEqual([
      'Define',
      '  Name square',
      '  Lambda',
      '    Parameter x',
      '    Application',
      '      Identifier *',
      '      Identifier x',
      '      Identifier x',
    ])
  })

  test('one root per statement, and a bare expression is shown as itself', () => {
    expect(treeOf('(import image)\n(display 1)\n(+ 1 2)').map((n) => n.label)).toEqual([
      'Import image',
      'Display',
      'Application',
    ])
  })

  test('literals are named by type and shown as written', () => {
    const [app] = treeOf('(f 1.50 "hi" #t #\\a null)')
    expect(app.children.map((n) => n.label)).toEqual([
      'Identifier f',
      'Number 1.50',
      'String "hi"',
      'Boolean #t',
      'Character #\\a',
      'Null',
    ])
  })

  test('every special form has its own label', () => {
    const src = `
      (let ([x 1] [y 2]) (begin x y))
      (if #t (and 1 2) (or 3 4))
      (cond [(= 1 2) 3] [else 4])
      (match 5 [(cons h _) h] [[a b] a])
      #(+ % 1)
      [1 2]
      {"a" 1}
      (struct point (x y))
      (lambda (a & rest) ??)`
    expect(outline(treeOf(src))).toEqual([
      'Let',
      '  Binding',
      '    Name x',
      '    Number 1',
      '  Binding',
      '    Name y',
      '    Number 2',
      '  Begin',
      '    Identifier x',
      '    Identifier y',
      'If',
      '  Boolean #t',
      '  And',
      '    Number 1',
      '    Number 2',
      '  Or',
      '    Number 3',
      '    Number 4',
      'Cond',
      '  Clause',
      '    Application',
      '      Identifier =',
      '      Number 1',
      '      Number 2',
      '    Number 3',
      '  Else clause',
      '    Number 4',
      'Match',
      '  Number 5',
      '  Clause',
      '    Constructor pattern',
      '      Constructor cons',
      '      Variable h',
      '      Wildcard',
      '    Identifier h',
      '  Clause',
      '    Vector pattern',
      '      Variable a',
      '      Variable b',
      '    Identifier a',
      'Anonymous function',
      '  Application',
      '    Identifier +',
      '    Identifier %',
      '    Number 1',
      'Vector',
      '  Number 1',
      '  Number 2',
      'Map literal',
      '  Entry',
      '    String "a"',
      '    Number 1',
      'Struct',
      '  Name point',
      '  Field x',
      '  Field y',
      'Lambda',
      '  Parameter a',
      '  Rest parameter rest',
      '  Hole',
    ])
  })

  test('the statements the other test leaves out', () => {
    const src = `
      (import image img)
      (import "lib.scm")
      (define-export y 1)
      (export y)`
    expect(outline(treeOf(src))).toEqual([
      'Import image as img',
      'Import "lib.scm"',
      'Define-export',
      '  Name y',
      '  Number 1',
      'Export',
      '  Name y',
    ])
    expect(treeOf(src)[2].name).toBe('the definition of y')
  })

  test('literal patterns, and a binding that destructures', () => {
    const src = `
      (match v [1 "one"] [#t "yes"] [_ "other"])
      (let ([(cons h t) lst]) h)`
    const [match, letForm] = treeOf(src)
    expect(match.children.slice(1).map((c) => c.children[0].label)).toEqual([
      'Number 1',
      'Boolean #t',
      'Wildcard',
    ])
    const [binding] = letForm.children
    expect(binding.short).toBe('a binding')
    expect(binding.children[0].name).toBe(
      'the cons pattern in the pattern of binding 1 of the let',
    )
  })

  test('a string over several lines is labelled on one', () => {
    const [display] = treeOf('(display "two\n   lines")')
    expect(display.children[0].label).toBe('String "two lines"')
  })

  test('spaces inside a string are kept', () => {
    // Otherwise "x  y" and "x y" would be two strings that look the same.
    const [display] = treeOf('(display "x  y")')
    expect(display.children[0].label).toBe('String "x  y"')
  })

  test('each node covers the source it stands for', () => {
    const [define] = treeOf(SQUARE)
    const [name, lambda] = define.children
    expect(sourceOf(SQUARE, define)).toBe(SQUARE)
    expect(sourceOf(SQUARE, name)).toBe('square')
    expect(sourceOf(SQUARE, lambda)).toBe('(lambda (x) (* x x))')
    expect(sourceOf(SQUARE, lambda.children[1])).toBe('(* x x)')
  })

  test('a binding, which has no node of its own, covers its name and value', () => {
    const src = '(let ([x 1]) x)'
    const [binding] = treeOf(src)[0].children
    expect(sourceOf(src, binding)).toBe('x 1')
  })

  test('a nested form is named by the role it plays in its parent', () => {
    const [define] = treeOf(SQUARE)
    const lambda = define.children[1]
    expect(define.name).toBe('the definition of square')
    expect(lambda.name).toBe('the lambda in the value of the definition of square')
    expect(lambda.children[1].name).toBe('the application of * in the body of the lambda')
    // Leaves are named for what they are, wherever they are.
    expect(lambda.children[0].name).toBe('the parameter x')
  })

  test('a clause is called by its position rather than "the clause in clause 2"', () => {
    const [cond] = treeOf('(cond [#f 1] [(= 1 2) 2] [else 3])')
    const [, second, otherwise] = cond.children
    expect(second.name).toBe('clause 2 of the cond')
    expect(second.children[0].name).toBe(
      'the application of = in the test of clause 2 of the cond',
    )
    expect(otherwise.name).toBe('the else clause of the cond')
  })

  test('arguments are numbered', () => {
    const [app] = treeOf('(+ 1 (* 2 3))')
    expect(app.children[2].name).toBe(
      'the application of * in argument 2 of the application of +',
    )
  })
})

describe('describeAstTree', () => {
  test('an empty file', () => {
    expect(describeAstTree(treeOf(''))).toBe('The source file is empty!')
  })

  test('a statement, then everything with parts, breadth first', () => {
    expect(describeAstTree(treeOf(SQUARE))).toBe(
      'The source file contains the definition of square. ' +
        'The definition of square contains: square, a lambda. ' +
        'The lambda in the value of the definition of square contains: x, an application of *. ' +
        'The application of * in the body of the lambda contains: *, x, x.',
    )
  })

  test('each statement is introduced in turn', () => {
    expect(describeAstTree(treeOf('5\n(import image)'))).toBe(
      'The source file contains the number 5. ' +
        'The source file contains the import of image.',
    )
  })
})
