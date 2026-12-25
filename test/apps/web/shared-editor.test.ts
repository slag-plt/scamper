import { readFileSync } from 'node:fs'
import { EditorView, runScopeHandlers } from '@codemirror/view'
import { getCM, Vim } from '@replit/codemirror-vim'
import { afterEach, describe, expect, test, vi } from 'vitest'
import * as Y from 'yjs'
import { setVimBindings } from '../../../src/app/web/editor-prefs'
import { createCodeMirrorEditorAdapter } from '../../../src/app/web/composables/codemirror-editor-adapter'
import { newText } from '../../../src/live/document'
import { initialize } from '../../../src/scamper'
import { required } from '../../dom'

// The editor on the text of a shared document (#902). Two of them here stand for
// two people, whose edits reach each other when `sync` is called.

await initialize()

const views: EditorView[] = []

afterEach(() => {
  setVimBindings(false)
  vi.useRealTimers()
  for (const view of views.splice(0)) view.destroy()
})

function openEditor(text: Y.Text, opts: { readOnly?: boolean; filename?: string } = {}) {
  const view = new EditorView({ parent: document.body })
  views.push(view)
  /** Of each edit, whose it was. */
  const edits: ('mine' | 'theirs')[] = []
  const editor = createCodeMirrorEditorAdapter(view, (isFromElsewhere) => {
    edits.push(isFromElsewhere ? 'theirs' : 'mine')
  })
  editor.openDocument(text, opts)
  const type = (at: number, insert: string) => {
    view.dispatch({ changes: { from: at, insert }, userEvent: 'input.type' })
  }
  return { view, editor, text, type, edits }
}

type Person = ReturnType<typeof openEditor>

/** Opens `contents` for two people. */
function openForTwo(contents: string, { partnerLooksOnly = false } = {}) {
  const text = newText(contents)
  const theirs = new Y.Doc().getText('contents')
  const [a, b] = [required(text.doc, 'a document'), required(theirs.doc, 'a document')]
  const sync = () => {
    Y.applyUpdate(b, Y.encodeStateAsUpdate(a))
    Y.applyUpdate(a, Y.encodeStateAsUpdate(b))
  }
  sync()
  // Not as programs, since a page has a language server for one of those only.
  const filename = 'notes.txt'
  return {
    me: openEditor(text, { filename }),
    partner: openEditor(theirs, { filename, readOnly: partnerLooksOnly }),
    sync,
  }
}

/** Checks that everyone has `contents`, on screen and in the document. */
function expectAll(people: Omit<Person, 'edits'>[], contents: string) {
  for (const { editor, text } of people) {
    expect(editor.getDoc()).toBe(contents)
    expect(text.toString()).toBe(contents)
  }
}

function press(view: EditorView, key: string, modifiers: KeyboardEventInit = {}) {
  runScopeHandlers(view, new KeyboardEvent('keydown', { key, ...modifiers }), 'editor')
}

describe('two people in one file', () => {
  test('see what the other types', () => {
    const { me, partner, sync } = openForTwo('(+ 1 2)\n')
    me.type(0, '; mine\n')
    partner.type('(+ 1 2)\n'.length, '; theirs\n')
    sync()
    expectAll([me, partner], '; mine\n(+ 1 2)\n; theirs\n')
  })

  // Nobody's program runs again because of what someone else types.
  test('can tell whose edit it was, also when it is undone', () => {
    const { me, partner, sync } = openForTwo('(+ 1 2)\n')
    partner.type(0, '; theirs\n')
    sync()
    me.type(0, '; mine\n')
    sync()
    me.editor.undo()
    sync()
    expect(me.edits).toEqual(['theirs', 'mine', 'mine'])
    expect(partner.edits).toEqual(['mine', 'theirs', 'theirs'])
  })

  test('each undo their own edits only', () => {
    const { me, partner, sync } = openForTwo('(+ 1 2)\n')
    partner.type(0, '; theirs\n')
    sync()
    expect(me.editor.status().canUndo).toBe(false)

    me.type(0, '; mine\n')
    sync()
    partner.type(0, ';; again\n')
    sync()
    me.editor.undo()
    sync()
    expectAll([me, partner], ';; again\n; theirs\n(+ 1 2)\n')

    me.editor.redo()
    sync()
    expectAll([me, partner], ';; again\n; mine\n; theirs\n(+ 1 2)\n')
  })

  test('also with the keys of Vim', () => {
    setVimBindings(true)
    const { me, partner, sync } = openForTwo('one\ntwo\n')
    const cm = required(getCM(me.view), 'Vim')
    Vim.handleKey(cm, 'x', 'user')
    partner.type('one\ntwo\n'.length, 'three\n')
    sync()
    expectAll([me, partner], 'ne\ntwo\nthree\n')
    Vim.handleKey(cm, 'u', 'user')
    sync()
    expectAll([me, partner], 'one\ntwo\nthree\n')
  })

  test('end with the same text, whatever they do', () => {
    let seed = 902
    const random = (below: number) => {
      seed = (seed * 1103515245 + 12345) % 2147483648
      return Math.floor((seed / 2147483648) * below)
    }
    for (let session = 0; session < 30; session++) {
      const { me, partner, sync } = openForTwo('(define x 1)\n(display x)\n')
      for (let i = 0; i < 40; i++) {
        const { view, editor, type } = random(2) === 0 ? me : partner
        // Also in the middle of a character that is two units long.
        const { length } = view.state.doc
        const at = random(length + 1)
        const action = random(10)
        if (action < 5) type(at, ['a', '(', '\n', '\u{1F600}'][random(4)])
        else if (action < 7) view.dispatch({ changes: { from: at, to: Math.min(length, at + 3) } })
        else if (action < 8) editor.undo()
        else if (action < 9) editor.redo()
        else sync()
      }
      sync()
      expectAll([me, partner], me.text.toString())
    }
  })
})

describe('half of a character that is two units long', () => {
  // 1F600 and 1F601 have the same first half.
  const [SMILE, GRIN] = ['\u{1F600}', '\u{1F601}']

  test.each([['l', 'X'], ['y', 'l', 'p']])('is made whole after the keys %s %s', (...keys) => {
    setVimBindings(true)
    const person = openEditor(newText(`${SMILE}bc`))
    const cm = required(getCM(person.view), 'Vim')
    for (const key of keys) Vim.handleKey(cm, key, 'user')
    expectAll([person], person.text.toString())
    Vim.handleKey(cm, 'u', 'user')
    expectAll([person], `${SMILE}bc`)
  })

  // What the editor finds when a browser or a keyboard puts one for the other.
  test('is all that an edit can say it changed', () => {
    const person = openEditor(newText(`a${SMILE}b`))
    person.view.dispatch({ changes: { from: 2, to: 3, insert: GRIN[1] } })
    expectAll([person], `a${GRIN}b`)
  })

  test('does not get in by itself', () => {
    const person = openEditor(newText('ab'))
    person.type(1, SMILE[0])
    expectAll([person], 'a\uFFFDb')
  })

  test('leaves the cursor and the selection where they were', () => {
    const { view, text } = openEditor(newText(`a${SMILE}b`))
    view.dispatch({ selection: { anchor: 2 } })
    for (const letter of 'xyz') view.dispatch(view.state.replaceSelection(letter))
    expect(text.toString()).toBe('a\uFFFDxyz\uFFFDb')

    view.dispatch({
      changes: { from: 0, to: view.state.doc.length, insert: `foo${SMILE[0]}bar` },
      selection: { anchor: 1, head: 5 },
    })
    view.dispatch(view.state.replaceSelection('-'))
    expect(text.toString()).toBe('f-ar')
  })
})

// One at the start of a line and one before code that Format indents, which the
// cursor then stays in front of.
test.each(['(define-export hash->list', '(lambda (f acc rev)'])(
  'formatting a long program leaves the cursor before %s', (code) => {
    const program = readFileSync('src/lib/prelude.scm', 'utf-8').replace(/^[ \t]+/gm, '')
    const at = program.indexOf(`\n${code}`) + 1
    expect(at).toBeGreaterThan(20_000)
    const { view, editor } = openEditor(newText(program))
    editor.selectRange(at, at)
    // The comparison stops at a time limit, which a busy machine may reach.
    vi.useFakeTimers({ toFake: ['Date'] })
    editor.format()

    const { head } = view.state.selection.main
    expect(editor.getDoc()).not.toBe(program)
    expect(editor.getDoc().slice(head, head + code.length)).toBe(code)
  })

test('a version that is restored is one edit, which can be undone', () => {
  const { me, partner, sync } = openForTwo('first\nmiddle\nlast\n')
  me.editor.replaceDoc('FIRST\r\nmiddle\r\nLAST\r\n')
  partner.type('first\nmid'.length, '-')
  sync()
  expectAll([me, partner], 'FIRST\nmid-dle\nLAST\n')
  me.editor.undo()
  sync()
  expectAll([me, partner], 'first\nmid-dle\nlast\n')
})

test('a file with the line breaks of Windows can be edited anywhere', () => {
  const { view, editor, text, type } = openEditor(newText('(+ 1 2)\r\n(+ 3 4)\r\n'))
  type(view.state.doc.length, '; end')
  expectAll([{ view, editor, text, type }], '(+ 1 2)\n(+ 3 4)\n; end')
})

test('a file that was left no longer reaches the editor, nor the editor it', () => {
  const [first, second] = [newText('first'), newText('second')]
  const { editor, type } = openEditor(first)
  editor.openDocument(second)
  first.insert(0, 'the ')
  expect(editor.getDoc()).toBe('second')
  type(0, 'the ')
  expect(second.toString()).toBe('the second')
  expect(first.toString()).toBe('the first')
})

test('a file that is opened again has the cursor where it was', () => {
  const { view, editor, text, type } = openEditor(newText('one two'))
  view.dispatch({ selection: { anchor: 3 } })
  editor.openDocument(text, { isAgain: true })
  type(view.state.selection.main.head, ',')
  expectAll([{ view, editor, text, type }], 'one, two')

  // Which can be shorter by then.
  editor.openDocument(newText('one'), { isAgain: true })
  expect(view.state.selection.main.head).toBe(3)
  editor.openDocument(newText('another'))
  expect(view.state.selection.main.head).toBe(0)
})

describe('a file that is for looking only', () => {
  const CODE = "(define   x '(1 2))\n"

  test('shows what others type', () => {
    const { me, partner, sync } = openForTwo(CODE, { partnerLooksOnly: true })
    me.type(0, '; mine\n')
    sync()
    expectAll([me, partner], `; mine\n${CODE}`)
  })

  test('cannot be changed by any command', () => {
    setVimBindings(true)
    const { view, editor, text, type } = openEditor(newText(CODE), { readOnly: true })
    editor.format()
    for (const key of ['x', 'd', 'd', 'p', 'J', 'i']) {
      Vim.handleKey(required(getCM(view), 'Vim'), key, 'user')
    }
    press(view, "'")
    press(view, 'i', { ctrlKey: true })
    press(view, 'Backspace')
    type(0, 'typed')
    expectAll([{ view, editor, text, type }], CODE)
  })

  test('is still brought up to date', () => {
    const { view, editor, text, type } = openEditor(newText('old'), { readOnly: true })
    editor.replaceDoc('new')
    // This undoes edits of a file that is for looking only too.
    press(view, 'u', { ctrlKey: true })
    expectAll([{ view, editor, text, type }], 'new')
  })
})

test('with no file open, a quote does not change the message', () => {
  const view = new EditorView({ parent: document.body })
  views.push(view)
  const editor = createCodeMirrorEditorAdapter(view, () => undefined)
  editor.initializeDummyDoc()
  const message = editor.getDoc()
  press(view, "'")
  editor.format()
  expect(editor.getDoc()).toBe(message)
})
