import { expect, test } from 'vitest'

import { filesToShare } from '../../../src/app/web/files-to-share'
import { refuseBinary } from '../../../src/fs/fs'

/** @returns what goes along with `filename` in a project of `files` */
function along(filename: string, files: Record<string, string>) {
  const entries = Object.keys(files).map((name) => ({ name, isDirectory: false, preview: '' }))
  return filesToShare(filename, entries, async (name) => {
    refuseBinary(name)
    return Promise.resolve(files[name])
  })
}

test('what a file imports goes along, and what that imports, each once', async () => {
  expect(await along('labs/a.scm', {
    'labs/a.scm': '(import "b.scm")\n(import "in/c.scm")\n(import image)',
    'labs/b.scm': '(import "in/c.scm")',
    'labs/in/c.scm': '(import "d.scm")\n(import "../a.scm")',
    // Around in a circle.
    'labs/in/d.scm': '(import "c.scm")',
    'b.scm': 'not this one',
  })).toEqual({ imported: ['labs/b.scm', 'labs/in/c.scm', 'labs/in/d.scm'], others: [] })
})

test('also of a file that does not parse, and without those that are not there', async () => {
  const files = { 'a.scm': '(import "gone.scm")\n(import "b.scm")\n(display (', 'b.scm': '1' }
  expect((await along('a.scm', files)).imported).toEqual(['b.scm'])
})

test('the others in its folder can go along, those that a program names first of all', async () => {
  expect(await along('labs/a.scm', {
    'labs/a.scm': '(import "b.scm")\n(import "cat.png")',
    'labs/b.scm': '(load-file "words.txt")',
    'labs/cat.png': '',
    'labs/words.txt': '',
    'labs/notes.txt': '',
    'labs/.a.scm.history': '',
    'labs/in/d.scm': '',
    'e.scm': '',
  })).toEqual({
    imported: ['labs/b.scm'],
    others: [
      { name: 'labs/cat.png', isNamed: true },
      { name: 'labs/words.txt', isNamed: true },
      { name: 'labs/notes.txt', isNamed: false },
    ],
  })
})

test('also what a program names in a folder below, by its path from there', async () => {
  expect((await along('labs/a.scm', {
    'labs/a.scm': '(import "in/b.scm")\n(load-file "data/words.txt")',
    // A program loads by names from its own folder, also in a file that it imports.
    'labs/in/b.scm': '(load-file "data/more.txt")',
    'labs/data/words.txt': '',
    'labs/data/more.txt': '',
    'labs/data/unused.txt': '',
    'labs/in/words.txt': '',
    'data/words.txt': 'not this one',
  })).others).toEqual([
    { name: 'labs/data/words.txt', isNamed: true },
    { name: 'labs/data/more.txt', isNamed: true },
  ])
})

test('a picture is not read', async () => {
  const files = { 'cat.png': '(import "b.scm")', 'b.scm': '' }
  expect(await along('cat.png', files))
    .toEqual({ imported: [], others: [{ name: 'b.scm', isNamed: false }] })
})
