import * as L from '../lpm'
import * as U from '../lpm/util'
import type { Exp, Identifier, Pat, Prog, Stmt, Unknown } from './ast'

/**
 * One node of a program's syntax tree, as the syntax tree panel shows it.
 *
 * Ported from the accessible AST viewer of 2025, which gave each node of the
 * reader's s-expressions the same three names. A screen reader announces
 * `label` as it moves through the tree, and {@link describeAstTree} reads the
 * whole file out in terms of `name` and `short`.
 */
export interface AstTreeNode {
  /** What the node's button says, e.g., "Define" or "Number 5". */
  label: string
  /**
   * How the description names it, e.g., "the lambda in the value of the
   * definition of square".
   */
  name: string
  /** How the description lists it among its parent's parts, e.g., "a lambda" or "5". */
  short: string
  /** The source the node covers. */
  range: L.Range
  children: AstTreeNode[]
}

/** A node before it has been placed in the tree, which is what decides its name. */
interface Shape {
  label: string
  /** How prose refers to it on its own, e.g., "the application of +". */
  ref: string
  short: string
  /** A leaf, whose name does not depend on where it sits. */
  atomic: boolean
  range: L.Range
  parts: Part[]
}

/**
 * A child, with the role it plays in its parent: "the body", "argument 2".
 *
 * A `member` is a child the role already names -- "clause 2", "binding 1" --
 * so it is called by its role rather than "the clause in clause 2".
 */
interface Part {
  role: string
  shape: Shape
  member: boolean
}

///// Shapes ///////////////////////////////////////////////////////////////////

/** "the lambda" to "a lambda", "the if" to "an if". */
function indefinite(ref: string): string {
  const noun = ref.replace(/^the /, '')
  return `${/^[aeiou]/.test(noun) ? 'an' : 'a'} ${noun}`
}

const capitalize = (s: string): string => s.charAt(0).toUpperCase() + s.slice(1)

const leaf = (label: string, ref: string, short: string, range: L.Range): Shape => ({
  label,
  ref,
  short,
  atomic: true,
  range,
  parts: [],
})

const form = (label: string, ref: string, range: L.Range, parts: Part[]): Shape => ({
  label,
  ref,
  short: indefinite(ref),
  atomic: false,
  range,
  parts,
})

const part = (role: string, shape: Shape): Part => ({ role, shape, member: false })

const member = (role: string, shape: Shape): Part => ({ role, shape, member: true })

/** Parts numbered from 1 in the order given: "argument 1", "argument 2", .... */
const numbered = (role: string, shapes: Shape[]): Part[] =>
  shapes.map((s, i) => part(`${role} ${String(i + 1)}`, s))

/** Like {@link numbered}, for children that the role names. */
const numberedMembers = (role: string, shapes: Shape[]): Part[] =>
  shapes.map((s, i) => member(`${role} ${String(i + 1)}`, s))

/** A name in a binding position, e.g., "Parameter x". */
const binder = (kind: string, id: Identifier): Shape =>
  leaf(`${kind} ${id.name}`, `the ${kind.toLowerCase()} ${id.name}`, id.name, id.range)

/** The range from the start of `first` to the end of `last`. */
const span = (first: L.Range, last: L.Range): L.Range => L.mkRange(first.begin, last.end)

/** A literal, named by its type and shown as it was written. */
function literal(value: L.Value, range: L.Range, src: string): Shape {
  if (U.isNull(value)) return leaf('Null', 'null', 'null', range)
  // A string can span lines, but a label is one line. Only the breaks are
  // folded: "a  b" and "a b" are different strings and must look it.
  const text = src
    .slice(range.begin.idx, range.end.idx + 1)
    .replace(/\s*\n\s*/g, ' ')
  const kind = U.isNumber(value)
    ? 'number'
    : U.isString(value)
      ? 'string'
      : U.isBoolean(value)
        ? 'boolean'
        : U.isChar(value)
          ? 'character'
          : 'value'
  return leaf(`${capitalize(kind)} ${text}`, `the ${kind} ${text}`, text, range)
}

/** A bracketed pair with no node of its own: a clause, a binding, an entry. */
const pair = (label: string, ref: string, first: Part, second: Part): Shape =>
  form(label, ref, span(first.shape.range, second.shape.range), [first, second])

/** How much of the text of an error its label shows. */
const ERROR_TEXT_LENGTH = 30

/** Something that does not parse, with what could still be read inside it. */
function unknown(e: Unknown, src: string): Shape {
  if (e.text === '') {
    return leaf('Missing', 'the missing part', 'a missing part', e.range)
  }
  const line = e.text.replace(/\s+/g, ' ')
  const text =
    line.length <= ERROR_TEXT_LENGTH ? line : `${line.slice(0, ERROR_TEXT_LENGTH)}…`
  return form(
    `Error ${text}`,
    `the error ${text}`,
    e.range,
    numbered(
      'part',
      e.parts.map((p) => expShape(p, src)),
    ),
  )
}

function patShape(p: Pat, src: string): Shape {
  switch (p.tag) {
    case 'pwild':
      return leaf('Wildcard', 'the wildcard', '_', p.range)
    case 'id':
      return binder('Variable', p)
    case 'plit':
      return literal(p.value, p.range, src)
    case 'pctor':
      return form('Constructor pattern', `the ${p.name.name} pattern`, p.range, [
        part('the constructor', binder('Constructor', p.name)),
        ...numbered(
          'argument',
          p.args.map((a) => patShape(a, src)),
        ),
      ])
    case 'pvec':
      return form(
        'Vector pattern',
        'the vector pattern',
        p.range,
        numbered(
          'element',
          p.args.map((a) => patShape(a, src)),
        ),
      )
    case 'unknown':
      return unknown(p, src)
  }
}

function expShape(e: Exp, src: string): Shape {
  const exp = (x: Exp) => expShape(x, src)
  switch (e.tag) {
    case 'lit':
      return literal(e.value, e.range, src)
    case 'id':
      return leaf(`Identifier ${e.name}`, `the identifier ${e.name}`, e.name, e.range)
    case 'hole':
      return leaf('Hole', 'the hole', '??', e.range)
    case 'app':
      return form(
        'Application',
        e.head.tag === 'id' ? `the application of ${e.head.name}` : 'the application',
        e.range,
        [part('the function', exp(e.head)), ...numbered('argument', e.args.map(exp))],
      )
    case 'lam':
      return form('Lambda', 'the lambda', e.range, [
        ...numbered(
          'parameter',
          e.params.map((p) => binder('Parameter', p)),
        ),
        ...(e.restParam === undefined
          ? []
          : [part('the rest parameter', binder('Rest parameter', e.restParam))]),
        part('the body', exp(e.body)),
      ])
    case 'let':
      return form('Let', 'the let', e.range, [
        // A member is named by its role ("binding 1 of the let"), so a
        // binding's own ref only goes into its short name, "a binding of x".
        ...numberedMembers(
          'binding',
          e.bindings.map(({ pat, value }) =>
            pat.tag === 'id'
              ? pair(
                  'Binding',
                  `the binding of ${pat.name}`,
                  part('the name', binder('Name', pat)),
                  part('the value', exp(value)),
                )
              : pair(
                  'Binding',
                  'the binding',
                  part('the pattern', patShape(pat, src)),
                  part('the value', exp(value)),
                ),
          ),
        ),
        part('the body', exp(e.body)),
      ])
    case 'begin':
      return form('Begin', 'the begin', e.range, numbered('expression', e.exps.map(exp)))
    case 'if':
      return form('If', 'the if', e.range, [
        part('the guard', exp(e.guard)),
        part('the then branch', exp(e.ifB)),
        part('the else branch', exp(e.elseB)),
      ])
    case 'match':
      return form('Match', 'the match', e.range, [
        part('the scrutinee', exp(e.scrutinee)),
        ...numberedMembers(
          'clause',
          e.branches.map(({ pat, body }) =>
            pair(
              'Clause',
              'the clause',
              part('the pattern', patShape(pat, src)),
              part('the body', exp(body)),
            ),
          ),
        ),
      ])
    case 'and':
      return form('And', 'the and', e.range, numbered('argument', e.exps.map(exp)))
    case 'or':
      return form('Or', 'the or', e.range, numbered('argument', e.exps.map(exp)))
    case 'cond':
      return form('Cond', 'the cond', e.range, [
        ...numberedMembers(
          'clause',
          e.branches.map(({ test, body }) =>
            pair(
              'Clause',
              'the clause',
              part('the test', exp(test)),
              part('the body', exp(body)),
            ),
          ),
        ),
        // The `else` keyword has no node, so the clause covers only its body.
        ...(e.elseBody === undefined
          ? []
          : [
              member(
                'the else clause',
                form('Else clause', 'the else clause', e.elseBody.range, [
                  part('the body', exp(e.elseBody)),
                ]),
              ),
            ]),
      ])
    case 'anonfn':
      return form('Anonymous function', 'the anonymous function', e.range, [
        part('the body', exp(e.body)),
      ])
    case 'vec':
      return form('Vector', 'the vector', e.range, numbered('element', e.exps.map(exp)))
    case 'obj':
      return form(
        'Map literal',
        'the map literal',
        e.range,
        numberedMembers(
          'entry',
          e.pairs.map(({ key, value }) =>
            pair('Entry', 'the entry', part('the key', exp(key)), part('the value', exp(value))),
          ),
        ),
      )
    case 'unknown':
      return unknown(e, src)
  }
}

function stmtShape(s: Stmt, src: string): Shape {
  switch (s.tag) {
    case 'import': {
      // The module and alias are plain strings without ranges, so an import is
      // a leaf.
      const module = s.kind === 'file' ? JSON.stringify(s.module) : s.module
      const alias = s.alias === undefined ? '' : ` as ${s.alias}`
      const ref = `the import of ${module}`
      return leaf(`Import ${module}${alias}`, ref, indefinite(ref), s.range)
    }
    case 'define':
    case 'defexport':
      return form(
        s.tag === 'define' ? 'Define' : 'Define-export',
        `the definition of ${s.name.name}`,
        s.range,
        [part('the name', binder('Name', s.name)), part('the value', expShape(s.value, src))],
      )
    case 'display':
      return form('Display', 'the display statement', s.range, [
        part('the value', expShape(s.value, src)),
      ])
    case 'export':
      return form(
        'Export',
        'the export statement',
        s.range,
        numbered(
          'name',
          s.names.map((n) => binder('Name', n)),
        ),
      )
    case 'struct':
      return form('Struct', `the struct ${s.name.name}`, s.range, [
        part('the name', binder('Name', s.name)),
        ...numbered(
          'field',
          s.fields.map((f) => binder('Field', f)),
        ),
      ])
    case 'stmtexp':
      // An expression at the top level is shown as itself, as it is written.
      return expShape(s.expr, src)
  }
}

///// Placement ////////////////////////////////////////////////////////////////

/**
 * Names `shape` for where it sits, as the original viewer did: a compound node
 * is "the X in <role> of <parent>", where the parent is named by its own
 * reference rather than its full name, so names stay short however deep.
 */
function place(shape: Shape, within?: { role: string; parent: string; member: boolean }): AstTreeNode {
  const ref =
    within?.member === true ? `${within.role} of ${within.parent}` : shape.ref
  const name =
    within === undefined || shape.atomic || within.member
      ? ref
      : `${ref} in ${within.role} of ${within.parent}`
  return {
    label: shape.label,
    name,
    short: shape.short,
    range: shape.range,
    children: shape.parts.map((p) =>
      place(p.shape, { role: p.role, parent: ref, member: p.member }),
    ),
  }
}

///// Entry points /////////////////////////////////////////////////////////////

/**
 * The syntax tree of `prog`, one root per statement.
 * @param src the source `prog` was parsed from, which literals are shown as
 */
export function buildAstTree(prog: Prog, src: string): AstTreeNode[] {
  return prog.map((s) => place(stmtShape(s, src)))
}

/**
 * Reads the tree out as prose, for a screen reader: each statement, then every
 * node with children, breadth first, listing what it contains.
 */
export function describeAstTree(nodes: AstTreeNode[]): string {
  if (nodes.length === 0) return 'The source file is empty!'
  return nodes
    .flatMap((root) => [
      `The source file contains ${root.name}.`,
      ...breadthFirst(root)
        .filter((n) => n.children.length > 0)
        .map(
          (n) =>
            `${capitalize(n.name)} contains: ${n.children.map((c) => c.short).join(', ')}.`,
        ),
    ])
    .join(' ')
}

/** `root` and its descendants, level by level. */
function breadthFirst(root: AstTreeNode): AstTreeNode[] {
  const from = (level: AstTreeNode[]): AstTreeNode[] =>
    level.length === 0 ? [] : [...level, ...from(level.flatMap((n) => n.children))]
  return from([root])
}
