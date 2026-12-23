import { EditorSelection, EditorState } from '@codemirror/state'
import { EditorView } from '@codemirror/view'
import { describe, expect, test } from 'vitest'
import { mkLoc, mkRange } from '../../../src/lpm'
import type { RecordedRow } from '../../../src/scheme/recorder'
import {
  MAX_SHOWN_ROWS,
  sourceAt,
  tableOf,
} from '../../../src/app/web/composables/use-values'
import {
  queriedMark,
  queriedRange,
  QueryExtension,
} from '../../../src/app/web/codemirror/extensions/query'

const row = (args: RecordedRow['args'], parent?: number): RecordedRow => ({
  args,
  parent,
  finished: true,
  value: 0,
})

describe('tableOf', () => {
  test('has a column per parameter', () => {
    const t = tableOf([row([1, 'a'])], ['n', 's'], '(f n s)')
    expect(t.columns).toEqual(['n', 's'])
    expect(t.rows[0].cells).toEqual([1, 'a'])
  })

  test('leaves out a column that would only repeat the value', () => {
    expect(tableOf([row([1, 'a'])], ['n', 's'], 's').columns).toEqual(['n'])
  })

  test('numbers rows that have nothing else to tell them apart', () => {
    const t = tableOf([row([]), row([])], [], '(f)')
    expect(t.columns).toEqual(['call'])
    expect(t.rows.map((r) => r.cells)).toEqual([[1], [2]])
    expect(tableOf([row([])], [], '(f)').columns).toEqual([])
  })

  test('indents only a recursion that branches', () => {
    const depths = (rows: RecordedRow[]) =>
      tableOf(rows, ['n'], 'x').rows.map((r) => r.depth)
    expect(depths([row([3]), row([2], 0), row([1], 1)])).toEqual([0, 0, 0])
    expect(depths([row([3]), row([2], 0), row([1], 0)])).toEqual([0, 1, 1])
  })

  test('draws a limited number of rows', () => {
    const rows = Array.from({ length: MAX_SHOWN_ROWS + 1 }, (_, i) => row([i]))
    expect(tableOf(rows, ['n'], 'x').rows).toHaveLength(MAX_SHOWN_ROWS)
  })
})

test('sourceAt keeps the shape of an expression that spans lines', () => {
  const src = '(define x\n  (above a\n         b))'
  const range = mkRange(mkLoc(2, 2, 12), mkLoc(3, 10, src.length - 2))
  expect(sourceAt(src, range)).toBe('(above a\n       b)')
  expect(sourceAt('(f x)', mkRange(mkLoc(1, 0, 0), mkLoc(1, 4, 4)))).toBe('(f x)')
})

describe('what the panel is asked about', () => {
  /** The code meant when `|` marks the caret, or a highlight's two ends. */
  function meant(marked: string): string {
    const from = marked.indexOf('|')
    const to = marked.lastIndexOf('|')
    const doc = marked.replaceAll('|', '')
    const state = EditorState.create({
      doc,
      selection: EditorSelection.single(from, to === from ? from : to - 1),
    })
    const r = queriedRange(state)
    return doc.slice(r.begin.idx, r.end.idx + 1)
  }

  test.each([
    ['(f |(g x)|)', '(g x)'],
    ['(f| (g x) |)', '(g x)'],
    ['(f |x)', 'x'],
    ['(f xy|)', 'y'],
    ['(f (g x)|)', ')'],
    ['(f x)|', ')'],
    ['|(f x)', '('],
    ['(f | x)', ' '],
  ])('%s means `%s`', (marked, expected) => {
    expect(meant(marked)).toBe(expected)
  })
})

describe('the underline', () => {
  const underlined = (view: EditorView) =>
    view.contentDOM.querySelector('.cm-queried')?.textContent

  test('covers the expression until an edit makes its values old', () => {
    const view = new EditorView({
      state: EditorState.create({ doc: '(f (g x))', extensions: QueryExtension }),
    })
    queriedMark.set(view, mkRange(mkLoc(1, 3, 3), mkLoc(1, 7, 7)))
    expect(underlined(view)).toBe('(g x)')
    view.dispatch({ changes: { from: 0, insert: ' ' } })
    expect(underlined(view)).toBeUndefined()

    queriedMark.set(view, mkRange(mkLoc(1, 4, 4), mkLoc(1, 8, 8)))
    queriedMark.set(view, null)
    expect(underlined(view)).toBeUndefined()
    view.destroy()
  })
})
