import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, getByRole, queryByRole, waitFor } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import StartHere from '../../../src/app/web/components/StartHere.vue'
import example from '../../../src/app/web/example.scm?raw'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import { runProgram } from '../../harness'
import { button } from '../page'
import { MockFileSystem } from '../../stubs/mock-file-system'

// What the IDE shows while no file is open. It used to be an editor that nobody could
// type in, with a comment that told to look for a sidebar.

vi.mock('../../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))
vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)
vi.mock(
  '../../../src/app/web/components/ResultsPane.vue',
  () => import('../../stubs/MockResultsPane.vue'),
)

await initialize()

const heading = (name: string) => queryByRole(document.body, 'heading', { name })

describe('in the IDE', () => {
  let fs: MockFileSystem
  let unmount: () => void = () => undefined

  beforeEach(() => {
    fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
  })

  afterEach(() => {
    unmount()
    vi.restoreAllMocks()
    document.body.innerHTML = ''
  })

  async function start() {
    const wrapper = mount(IdeApp, { attachTo: document.body })
    unmount = () => { wrapper.unmount() }
    await findByRole(document.body, 'button', { name: 'New Program…' })
    await flushPromises()
  }

  const isOpen = (name: string) =>
    waitFor(() => {
      expect(button(`Open ${name}`).closest('.selected')).not.toBeNull()
      expect(heading('No file is open')).toBeNull()
    })

  test('a new program can be made from there', async () => {
    await start()
    expect(heading('Start with a program')).not.toBeNull()
    button('New Program…').click()
    await findByRole(document.body, 'dialog', { name: 'New file' })
  })

  test('the example becomes a file, which is opened instead of made again', async () => {
    await start()
    button('Open an Example').click()
    await isOpen('example.scm')
    expect(await fs.loadFile('example.scm')).toBe(example)
    expect(queryByRole(document.body, 'button', { name: 'Open an Example' })).toBeNull()

    getByRole(document.body, 'menuitem', { name: 'File' }).click()
    await flushPromises()
    getByRole(document.body, 'menuitem', { name: /^Close File/ }).click()
    await waitFor(() => { expect(heading('No file is open')).not.toBeNull() })

    await fs.saveFile('example.scm', '"mine"')
    button('Open an Example').click()
    await isOpen('example.scm')
    expect(await fs.loadFile('example.scm')).toBe('"mine"')
  })

  test('the drawer says where the files are, and offers them for download', async () => {
    await start()
    expect(document.body.textContent).toContain('saved only in this browser')
    expect(queryByRole(document.body, 'button', { name: 'Download all files' })).toBeNull()
    button('Open an Example').click()
    await isOpen('example.scm')
    button('Download all files').click()
    await findByRole(document.body, 'dialog', { name: 'Export files' })
  })
})

test('the example runs', async () => {
  const log = await runProgram(example)
  expect(log.filter((line) => line.includes('error'))).toEqual([])
  expect(log.length).toBeGreaterThan(0)
})

describe('nothing can be made', () => {
  afterEach(() => { document.body.innerHTML = '' })

  test.each([
    ['in a project to look at', { hasFiles: true, isViewOnly: true, isOutOfReach: false },
      'Open one from the list of files.'],
    ['in an empty one', { hasFiles: false, isViewOnly: true, isOutOfReach: false },
      'This project has no files yet.'],
    ['without the server', { hasFiles: false, isViewOnly: false, isOutOfReach: true },
      'cannot be reached'],
  ])('%s', (_, props, says) => {
    const wrapper = mount(StartHere, { props, attachTo: document.body })
    expect(heading('No file is open')).not.toBeNull()
    expect(wrapper.text()).toContain(says)
    expect(queryByRole(document.body, 'button')).toBeNull()
    wrapper.unmount()
  })
})
