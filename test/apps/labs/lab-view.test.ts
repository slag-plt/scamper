import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

beforeEach(() => {
  installMemoryStorage()
  vi.resetModules()
})
afterEach(() => { uninstallMemoryStorage() })

/** @returns what a page that is opened now has */
const open = () => import('../../../src/app/labs/lab-view')

test('a lab has tiles until one chooses the list, which the browser remembers', async () => {
  const { labView, setLabView } = await open()
  expect(labView.value).toBe('tiles')
  setLabView('list')
  expect(labView.value).toBe('list')
  vi.resetModules()
  expect((await open()).labView.value).toBe('list')
})

test('it can be chosen without storage too', async () => {
  vi.spyOn(localStorage, 'getItem').mockImplementation(() => { throw new Error('no') })
  vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new Error('no') })
  const { labView, setLabView } = await open()
  expect(labView.value).toBe('tiles')
  setLabView('list')
  expect(labView.value).toBe('list')
})
