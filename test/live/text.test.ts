import { describe, expect, test } from 'vitest'
import * as Y from 'yjs'
import { newText } from '../../src/live/document'
import { editsBetween, editTo, isDocumentName, normalise } from '../../src/live/text'

describe('normalise', () => {
  test.each([
    ['a\r\nb\rc\n', 'a\nb\nc\n'],
    // Left alone, since deleting what is before one can put it at the start.
    ['\uFEFFa\uFEFFb', '\uFEFFa\uFEFFb'],
    ['half \uD83D and \uDE00', 'half \uFFFD and \uFFFD'],
    ['whole \u{1F600}', 'whole \u{1F600}'],
  ])('%j', (contents, normal) => {
    expect(normalise(contents)).toBe(normal)
    expect(normalise(normal)).toBe(normal)
  })
})

function docOf(text: Y.Text): Y.Doc {
  if (text.doc === null) throw new Error('This text is in no document')
  return text.doc
}

/** @returns two copies of a text, and how to exchange the edits made to them */
function shared(contents: string) {
  const mine = newText(contents)
  const theirs = new Y.Doc().getText('contents')
  const sync = () => {
    const [a, b] = [docOf(mine), docOf(theirs)]
    Y.applyUpdate(b, Y.encodeStateAsUpdate(a))
    Y.applyUpdate(a, Y.encodeStateAsUpdate(b))
  }
  sync()
  return { mine, theirs, sync }
}

describe('editTo', () => {
  test('keeps what a partner types between the first and last change', () => {
    const { mine, theirs, sync } = shared('first\nmiddle\nlast\n')
    const cursor = Y.createRelativePositionFromTypeIndex(theirs, 'first\nmid'.length)

    editTo(mine, 'FIRST\nmiddle\nLAST\n')
    theirs.insert('first\nmid'.length, '-')
    sync()

    expect(mine.toString()).toBe('FIRST\nmid-dle\nLAST\n')
    expect(theirs.toString()).toBe(mine.toString())
    const at = Y.createAbsolutePositionFromRelativePosition(cursor, docOf(theirs))
    expect(at?.index).toBe('FIRST\nmid-'.length)
  })

  test('takes contents of any kind, and is one change to whoever watches', () => {
    const text = newText('a\nb\nc\n')
    let changes = 0
    text.observe(() => { changes++ })
    editTo(text, 'A\r\nb\r\nC \uD83D\r\n')
    expect(text.toString()).toBe('A\nb\nC \uFFFD\n')
    editTo(text, 'A\r\nb\r\nC \uFFFD\r\n')
    expect(changes).toBe(1)
  })

  // The two are alike in their first half, or in their second.
  test.each([['\u{1F600}', '\u{1F601}'], ['\u{1F600}', '\u{1FA00}']])(
    'replaces a character that is two units long as a whole', (before, after) => {
      const { mine, theirs, sync } = shared(`a${before}b`)
      editTo(mine, `a${after}b`)
      sync()
      expect(theirs.toString()).toBe(`a${after}b`)
    })

  test('reaches any text from any other, whole characters at a time', () => {
    // Few kinds of character, so that the texts have much in common, and two
    // that start alike, which a difference could cut in half.
    const alphabet = ['a', 'b', '\n', '(', '\u{1F600}', '\u{1F601}', 'e\u0301']
    let seed = 465
    const random = (below: number) => {
      seed = (seed * 1103515245 + 12345) % 2147483648
      return Math.floor((seed / 2147483648) * below)
    }
    const randomText = () =>
      Array.from({ length: random(40) }, () => alphabet[random(alphabet.length)]).join('')

    for (let i = 0; i < 2000; i++) {
      const { mine, theirs, sync } = shared(randomText())
      const next = randomText()
      editTo(mine, next)
      sync()
      expect(mine.toString()).toBe(next)
      expect(theirs.toString()).toBe(next)
    }
  })
})

// Each takes minutes without a limit.
test.each([
  ['with nothing in common', 'alpha beta gamma '.repeat(60_000), '1234 56789 (+ 1) '.repeat(60_000)],
  ['that repeat themselves', 'ab'.repeat(500_000), `${'ba'.repeat(500_000)}c`],
  ['one of which is short', 'ab'.repeat(500_000), `${'ba'.repeat(40_000)}c`],
])('two long texts %s are compared in no time', (_, a, b) => {
  const start = performance.now()
  editsBetween(a, b)
  expect(performance.now() - start).toBeLessThan(5000)
})

test('of a long text, only the part that differs is replaced', () => {
  const long = 'ab'.repeat(500_000)
  expect(editsBetween(`${long}x${long}`, `${long}yz${long}`)).toEqual([
    { from: 1_000_000, to: 1_000_001, insert: 'yz' },
  ])
  expect(editsBetween(long, long)).toEqual([])
})

test.each([
  ['a.scm', true], ['labs/a.scm', true], ['notes', true], ['data.csv', true],
  ['a.png', false], ['labs/a.MP3', false], ['.config', false], ['labs/.folder', false],
])('%s is edited as a document: %s', (name, expected) => {
  expect(isDocumentName(name)).toBe(expected)
})
