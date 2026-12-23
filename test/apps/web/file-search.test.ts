import { describe, expect, test } from 'vitest'
import {
  findLine,
  findText,
  hasSearchableContents,
  isSearch,
  searchFiles,
} from '../../../src/app/web/file-search'

const file = (name: string) => ({ name, preview: null, isDirectory: false })

describe('findText', () => {
  test('finds the first place, whatever the case', () => {
    expect(findText('one Two two', 'TWO')).toEqual({ from: 4, to: 7 })
    expect(findText('one', 'two')).toBeUndefined()
  })

  test('takes every character literally', () => {
    for (const text of ['(f . x)', '[a-z]+', 'a|b', '$^', '\\d', '{x}', '*?']) {
      expect(findText(`axbb ${text}`, text)).toEqual({
        from: 5,
        to: 5 + text.length,
      })
    }
  })

  // Lower-casing İ makes it one longer, which would shift what comes after.
  test('is not thrown off by letters whose cases differ in length', () => {
    expect(findText('İİ map', 'MAP')).toEqual({ from: 3, to: 6 })
  })
})

describe('findLine', () => {
  test('gives the line and its number, split around the text', () => {
    expect(findLine('; a\n  (map f xs)  \n(map g ys)', 'map')).toEqual({
      number: 2,
      before: '(',
      found: 'map',
      after: ' f xs)',
    })
  })

  test('keeps the text as the file has it', () => {
    expect(findLine('(define Shout 1)', 'shout')?.found).toBe('Shout')
  })

  test('counts lines whatever they end in', () => {
    for (const newline of ['\n', '\r\n', '\r']) {
      expect(findLine(`a${newline}b${newline}c d${newline}e`, 'c')).toEqual({
        number: 3,
        before: '',
        found: 'c',
        after: ' d',
      })
    }
  })

  test('shortens what is before the text, so that a narrow drawer shows it', () => {
    expect(findLine('(define a-very-long-name (map f xs))', 'map')).toEqual({
      number: 1,
      before: '…-long-name (',
      found: 'map',
      after: ' f xs))',
    })
  })
})

test('a line of any length is cut after the text too', () => {
  const line = findLine(`x${'y'.repeat(1_000_000)}`, 'x')
  expect(line?.after).toBe('y'.repeat(200))
})

describe('searchFiles', () => {
  const contents = new Map<string, string | null | undefined>([
    ['map.scm', '(map f xs)'],
    ['lab.scm', '; a lab\n(map g ys)'],
    ['unread.scm', null],
    ['reading.scm', undefined],
  ])
  const files = [...contents.keys(), 'heat-map.png', 'other.scm'].map(file)
  const names = (text: string) =>
    searchFiles(files, contents, text).map((m) => m.file.name)

  test('finds names and contents, in the order of the drawer', () => {
    expect(names('map')).toEqual(['map.scm', 'lab.scm', 'heat-map.png'])
  })

  test('gives a line only for a file whose name does not match', () => {
    expect(
      searchFiles(files, contents, 'map').map((m) => m.line?.number),
    ).toEqual([undefined, 2, undefined])
  })

  test('finds a file without contents by its name', () => {
    expect(names('unread')).toEqual(['unread.scm'])
    expect(names('reading')).toEqual(['reading.scm'])
  })
})

test('only spaces are nothing to search for', () => {
  expect([isSearch(''), isSearch('  '), isSearch(' a')]).toEqual([false, false, true])
})

test('a binary or hidden file has no contents to search', () => {
  expect(
    ['lab.scm', 'data.csv', 'cat.png', '.lab.scm.history'].map(hasSearchableContents),
  ).toEqual([true, true, false, false])
})
