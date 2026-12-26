import { afterEach, beforeEach, expect, test } from 'vitest'

import {
  addressToShare,
  openPageProject,
  takeFileToShare,
} from '../../../src/app/web/page-project'
import { BrowserProjects } from '../../../src/fs/browser-projects'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../../stubs/opfs'

beforeEach(() => {
  installMemoryStorage()
  installStorage()
})

afterEach(() => {
  window.history.replaceState(null, '', '/')
  uninstallStorage()
  uninstallMemoryStorage()
})

test('a page is told of a file to share by its address, and only once', async () => {
  const here = new BrowserProjects()
  const id = await here.create('lab 4')
  const file = 'faces #2 (50%).scm'
  window.history.replaceState(null, '', addressToShare(id, file))
  // Which writes the address anew.
  await openPageProject(here)
  expect(takeFileToShare()).toBe(file)
  expect(window.location.search + window.location.hash).toBe(`?project=${id}`)
  expect(takeFileToShare()).toBeNull()
})
