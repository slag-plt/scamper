import { describe, expect, test } from 'vitest'
import { EditorState, Text } from '@codemirror/state'
import { EditorView } from '@codemirror/view'
import { parser } from '../../../src/scheme/generated/parser.js'
import { ScamperSupport } from '../../../src/app/web/codemirror/extensions/language'
import { mkFreshEditorState } from '../../../src/app/web/codemirror/codemirror'
import { scamperMode } from '../../../src/app/web/codemirror/modes'
import { mkParsedState } from './parsed-state'
import {
  cursorStatus,
  dedupeCursorStatus,
  formPathAt,
  statementAt,
  type CursorStatus,
} from '../../../src/app/web/codemirror/enclosing-form'
import { newText } from '../../../src/live/document'

// Cursor position is marked with a `|` placed strictly inside the target token
// (so resolveInner's left-bias lands on that token, not an adjacent one). The
// marker is stripped before parsing and its index is used as the offset.
function pathAtCursor(marked: string): string[] {
  const pos = marked.indexOf('|')
  if (pos < 0) throw new Error('test source needs a | cursor marker')
  const src = marked.slice(0, pos) + marked.slice(pos + 1)
  return formPathAt(parser.parse(src), pos)
}

describe('formPathAt', () => {
  test('breadcrumb from outermost statement down to a leaf atom', () => {
    // Cursor inside the `10` in the cond branch.
    expect(
      pathAtCursor('(define f (lambda (num) (cond [(pos? num) 1|0] [else 20])))'),
    ).toEqual(['define', 'lambda', 'cond', 'number'])
  })

  test('includes application and names the identifier under the cursor', () => {
    // Cursor inside `num` within the application `(pos? num)`.
    expect(
      pathAtCursor('(define f (lambda (num) (cond [(pos? nu|m) 10] [else 20])))'),
    ).toEqual(['define', 'lambda', 'cond', 'application', 'identifier'])
  })

  test('top-level whitespace yields an empty path', () => {
    expect(pathAtCursor('(define x 10)\n|\n(define y 20)')).toEqual([])
  })

  test('names string literals', () => {
    expect(pathAtCursor('(define s "hel|lo")')).toEqual(['define', 'string'])
  })

  test('skips the bare-expression wrapper and names booleans', () => {
    expect(pathAtCursor('(if #|t 10 20)')).toEqual(['if', 'boolean'])
  })

  test('let binding value vs. body', () => {
    expect(pathAtCursor('(let ([count 1|0]) count)')).toEqual(['let', 'number'])
    expect(pathAtCursor('(let ([count 10]) cou|nt)')).toEqual([
      'let',
      'identifier',
    ])
  })

  test('match branch patterns are labeled', () => {
    expect(pathAtCursor('(match lst [(cons h|d tl) hd])')).toEqual([
      'match',
      'pattern',
      'identifier',
    ])
  })

  test('vector literal', () => {
    expect(pathAtCursor('(define v [1 2 3|0])')).toEqual([
      'define',
      'vector',
      'number',
    ])
  })

  test('map literal', () => {
    expect(pathAtCursor('(define m {"a" 1|0})')).toEqual([
      'define',
      'map literal',
      'number',
    ])
  })
})

describe('statementAt', () => {
  /** The first line of the statement meant by a cursor at the `|`, or null. */
  function meantBy(marked: string): string | null {
    const pos = marked.indexOf('|')
    const src = marked.replace('|', '')
    const at = statementAt(parser.parse(src), Text.of(src.split('\n')), pos)
    return at === null ? null : src.slice(at.idx).split('\n')[0]
  }

  test.each([
    ['inside', '(a)\n(b (c| 1))\n(d)', '(b (c 1))'],
    ['right before it', '(a)\n|(b)\n(d)', '(b)'],
    ['right after it', '(a)\n(b)|\n(d)', '(b)'],
    ['at the end of the program', '(a)\n(b)|', '(b)'],
    ['between two that touch', '(a)|(b)', '(b)'],
    ['right after the first of two', '(a)| (b)', '(a) (b)'],
    ['right before the second of two', '(a) |(b)', '(b)'],
    ['nearer to the second of two', '(a)    | (b)', '(b)'],
    ['in the comment behind it', '(a)\n(b) ; n|ote\n(d)', '(b) ; note'],
    ['before an indented one', '(a)\n|    (b)\n(d)', '(b)'],
    ['on an empty line within it', '(a)\n(b\n|\n  1)\n(d)', '(b'],
    ['in a comment within it', '(b\n  ; n|ote\n  1)\n(d)', '(b'],
    ['behind the last line of a longer one', '(b\n  1)  |\n(d)', '(b'],
    ['on a name by itself', 'x|\ny', 'x'],
  ])('is the one %s', (_, marked, statement) => {
    expect(meantBy(marked)).toBe(statement)
  })

  test.each([
    ['an empty line', '(a)\n|\n(b)'],
    ['a line with only a comment', '(a)\n; n|ote\n(b)'],
    ['the empty line at the end', '(a)\n|'],
    ['an empty program', '|'],
    ['a stray bracket', '(a)\n)|\n(b)'],
  ])('there is none on %s', (_, marked) => {
    expect(meantBy(marked)).toBeNull()
  })
})

describe('cursorStatus', () => {
  // Exercises the production path: status read off a real CodeMirror state
  // configured with ScamperSupport, at state.selection.head. In the app the
  // EditorView drives parsing; here mkParsedState forces it and publishes it,
  // which the ensureSyntaxTree call that stood here did not do (#636).
  function statusAt(doc: string, anchor: number) {
    return cursorStatus(
      mkParsedState({
        doc,
        selection: { anchor },
        extensions: [ScamperSupport()],
      }),
    )
  }

  test('reads breadcrumb plus 1-based line/column on a single line', () => {
    const doc = '(define f (lambda (num) (cond [(pos? num) 10] [else 20])))'
    const anchor = doc.indexOf('10') + 1
    const status = statusAt(doc, anchor)
    expect(status.path).toEqual(['define', 'lambda', 'cond', 'number'])
    expect(status.line).toBe(1)
    expect(status.column).toBe(anchor + 1)
  })

  test('computes 1-based line/column across multiple lines', () => {
    const doc = '(define x\n  10)'
    const status = statusAt(doc, doc.indexOf('10') + 1)
    expect(status.line).toBe(2)
    expect(status.column).toBe(4)
    expect(status.path).toEqual(['define', 'number'])
    expect(status.statement).toEqual({ line: 1, col: 0, idx: 0 })
  })

  test('has no statement in a file that is not a program', () => {
    expect(cursorStatus(EditorState.create({ doc: 'words' })).statement).toBeNull()
  })
})

describe('dedupeCursorStatus', () => {
  test('notifies only when the status key changes', () => {
    const seen: CursorStatus[] = []
    const notify = dedupeCursorStatus((s) => seen.push(s))
    notify({ line: 1, column: 1, path: [], statement: null })
    notify({ line: 1, column: 1, path: [], statement: null }) // identical -> skipped
    notify({ line: 1, column: 2, path: [], statement: null }) // column changed
    notify({ line: 1, column: 2, path: ['define'], statement: null }) // path changed
    notify({ line: 2, column: 2, path: ['define'], statement: null }) // line changed
    expect(seen).toEqual([
      { line: 1, column: 1, path: [], statement: null },
      { line: 1, column: 2, path: [], statement: null },
      { line: 1, column: 2, path: ['define'], statement: null },
      { line: 2, column: 2, path: ['define'], statement: null },
    ])
  })

  test('a longer path at the same line/column still notifies', () => {
    const seen: CursorStatus[] = []
    const notify = dedupeCursorStatus((s) => seen.push(s))
    notify({ line: 1, column: 2, path: ['a'], statement: null })
    notify({ line: 1, column: 2, path: ['a', 'b'], statement: null })
    expect(seen).toHaveLength(2)
  })

  test('each deduper keeps independent memory', () => {
    const a: CursorStatus[] = []
    const b: CursorStatus[] = []
    const na = dedupeCursorStatus((s) => a.push(s))
    const nb = dedupeCursorStatus((s) => b.push(s))
    na({ line: 1, column: 1, path: [], statement: null })
    nb({ line: 1, column: 1, path: [], statement: null })
    expect(a).toHaveLength(1)
    expect(b).toHaveLength(1)
  })
})

describe('onCursorChange wiring (codemirror.ts)', () => {
  // A real EditorView exercises the update-listener + dedup path end-to-end
  // (jsdom is fine for dispatch; see query-decorations.test.ts).
  function mountEditor(doc: string) {
    const calls: CursorStatus[] = []
    const view = new EditorView({
      state: mkFreshEditorState(newText(doc), {
        dirtyAction: () => {
          /* empty */
        },
        onCursorChange: (s) => calls.push(s),
        isReadOnly: false,
        mode: scamperMode,
      }),
      parent: document.createElement('div'),
    })
    return { view, calls }
  }

  test('notifies with 1-based line/column when the cursor moves', () => {
    const doc = '(define x\n  10)'
    const { view, calls } = mountEditor(doc)
    view.dispatch({ selection: { anchor: doc.indexOf('10') + 1 } })
    expect(calls.at(-1)).toMatchObject({ line: 2, column: 4 })
    view.destroy()
  })

  test('does not re-notify when the cursor stays put', () => {
    const doc = '(define x 10)'
    const { view, calls } = mountEditor(doc)
    view.dispatch({ selection: { anchor: 5 } })
    const n = calls.length
    view.dispatch({ selection: { anchor: 5 } }) // same position -> deduped
    expect(calls).toHaveLength(n)
    view.destroy()
  })
})
