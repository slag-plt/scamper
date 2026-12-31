import { syntaxTree } from '@codemirror/language'
import type { EditorState, Text } from '@codemirror/state'
import type { SyntaxNode, Tree } from '@lezer/common'
import { mkLoc, type Loc } from '../../../lpm/range'

// Lezer node names -> the short labels shown in the status-bar breadcrumb.
// Covers special forms, top-level statements, patterns, and leaf atoms. Node
// types absent from this map (structural wrappers like Program/SExpr, brackets,
// the specialized keyword tokens, and error nodes) are simply skipped when
// building a path -- their meaningful ancestor/child still gets a crumb.
const FORM_LABELS: Record<string, string> = {
  // Statements
  Define: 'define',
  DefineExport: 'define-export',
  Export: 'export',
  Display: 'display',
  Struct: 'struct',
  Import: 'import',
  // Special forms
  Lambda: 'lambda',
  If: 'if',
  Let: 'let',
  LetStar: 'let*',
  Cond: 'cond',
  Match: 'match',
  And: 'and',
  Or: 'or',
  Begin: 'begin',
  AnonFn: 'anonymous function',
  Vector: 'vector',
  Obj: 'map literal',
  Application: 'application',
  // Patterns
  PApp: 'pattern',
  PVector: 'vector pattern',
  // Atoms
  Number: 'number',
  String: 'string',
  Boolean: 'boolean',
  Char: 'char',
  Identifier: 'identifier',
  Hole: 'hole',
  LineComment: 'comment',
}

/**
 * Builds the breadcrumb of enclosing syntactic forms at a document offset.
 * @param tree a Lezer parse tree of a Scamper program
 * @param pos a document offset
 * @returns short labels, outermost statement first down to the leaf at `pos`
 */
export function formPathAt(tree: Tree, pos: number): string[] {
  const path: string[] = []
  let node: SyntaxNode | null = tree.resolveInner(pos, -1)
  while (node) {
    // Record indexing is typed as `string`, but this is a partial map: node
    // types with no label (wrappers, brackets, keyword tokens) return undefined.
    const label = FORM_LABELS[node.name] as string | undefined
    if (label !== undefined) path.push(label)
    node = node.parent
  }
  return path.reverse()
}

/**
 * Decides which statement someone means by where the cursor is: the nearest one that is at
 * least partly on the cursor's line, which is the one around it if there is one.
 * @param tree a Lezer parse tree of a Scamper program
 * @returns where that statement begins, or null on a line without one
 */
export function statementAt(tree: Tree, doc: Text, pos: number): Loc | null {
  if (tree.type.name !== 'Program') return null
  const line = doc.lineAt(pos)
  let nearest: number | null = null
  let shortest = Infinity
  // Back from the end of the line, until one ends before the line begins.
  for (
    let node = tree.topNode.childBefore(line.to + 1);
    node !== null && node.to > line.from;
    node = node.prevSibling
  ) {
    if (node.type.isError || node.name === 'LineComment') continue
    // Right after its last character is one away, as is right before its first.
    const distance = pos < node.from ? node.from - pos : Math.max(0, pos - node.to + 1)
    if (distance <= shortest) {
      nearest = node.from
      shortest = distance
    }
  }
  if (nearest === null) return null
  const { line: number, columnOffset } = lineColumnAt(doc, nearest)
  return mkLoc(number, columnOffset, nearest)
}

/**
 * The 1-based line and 0-based column offset of `offset` within `doc`. The
 * 0-based column matches Loc's convention; callers that display it (the status
 * bar) add 1.
 */
export function lineColumnAt(
  doc: Text,
  offset: number,
): { line: number; columnOffset: number } {
  const line = doc.lineAt(offset)
  return { line: line.number, columnOffset: offset - line.from }
}

/** The cursor's position and enclosing-form breadcrumb, for the status bar. */
export interface CursorStatus {
  /** 1-based line number. */
  line: number
  /** 1-based column number. */
  column: number
  /** Enclosing-form breadcrumb, outermost first (see {@link formPathAt}). */
  path: string[]
  /** Where the statement begins that would be stepped (see {@link statementAt}). */
  statement: Loc | null
}

/**
 * Reads the cursor's line/column, enclosing-form breadcrumb and statement off the
 * editor's live (incrementally-maintained) syntax tree.
 */
export function cursorStatus(state: EditorState): CursorStatus {
  const head = state.selection.main.head
  const { line, columnOffset } = lineColumnAt(state.doc, head)
  return {
    line,
    column: columnOffset + 1,
    path: formPathAt(syntaxTree(state), head),
    statement: statementAt(syntaxTree(state), state.doc, head),
  }
}

/**
 * Wraps `notify` so it fires only when the cursor status actually changes -- a
 * cheap guard against redundant notifications (e.g. an edit that leaves the
 * cursor put). Each call returns a fresh deduper with its own memory.
 */
export function dedupeCursorStatus(
  notify: (status: CursorStatus) => void,
): (status: CursorStatus) => void {
  let lastKey: string | null = null
  return (status) => {
    const key = [
      status.line, status.column, status.statement?.idx, ...status.path,
    ].join('|')
    if (key !== lastKey) {
      lastKey = key
      notify(status)
    }
  }
}
