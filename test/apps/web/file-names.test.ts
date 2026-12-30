import { expect, test } from 'vitest'
import { splitName, withSuffix } from '../../../src/app/web/file-names'

test.each([
  ['lab1.scm', 'lab1', '.scm'],
  ['a.tar.gz', 'a.tar', '.gz'],
  ['README', 'README', ''],
  ['.hidden', '.hidden', ''],
])('%s is %s and "%s"', (base, stem, suffix) => {
  expect(splitName(base)).toEqual([stem, suffix])
})

test.each([
  ['lab1', '.scm', 'lab1.scm'],
  ['notes.txt', '.scm', 'notes.txt'],
  ['lab1', '', 'lab1'],
  ['', '.scm', ''],
])('"%s" with "%s" is "%s"', (typed, suffix, name) => {
  expect(withSuffix(typed, suffix)).toBe(name)
})
