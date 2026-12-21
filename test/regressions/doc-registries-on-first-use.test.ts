import { expect, test } from 'vitest'
import { docRegistry, moduleDocRegistry } from '../../src/lib'
import { librarySources } from '../../src/lib/generated/sources'

// The doc registries are parsed from the library sources on first use rather
// than by initializeLibs(): only the editor, the docs page and the CLI's
// --check read them, so a page load and an ordinary run need not pay (#489).

test('each registry is built once and then shared', () => {
  expect(docRegistry()).toBe(docRegistry())
  expect(moduleDocRegistry()).toBe(moduleDocRegistry())
})

test('the function registry has an entry for every library', () => {
  expect([...docRegistry().keys()].sort()).toEqual(librarySources.map(([name]) => name).sort())
  expect(docRegistry().get('prelude')?.get('map')).toBeDefined()
})
