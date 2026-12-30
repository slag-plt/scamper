import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, fireEvent, getByRole } from '@testing-library/dom'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { MockFileSystem } from '../../stubs/mock-file-system'
import { initialize } from '../../../src/scamper'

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

// A name without a suffix used to make a plain text file, which cannot be run
// (#833).
describe('the suffix of a new file', () => {
  let fs: MockFileSystem

  beforeEach(() => {
    fs = new MockFileSystem()
    FS.setBackend(FS.localBackend(fs))
  })

  afterEach(() => {
    vi.restoreAllMocks()
    document.body.innerHTML = ''
  })

  /** Opens the prompt for a new file in a fresh IDE, and hands it to `body`. */
  async function withPrompt(
    body: (prompt: HTMLElement, input: HTMLInputElement) => Promise<void>,
  ) {
    const wrapper = mount(IdeApp, { attachTo: document.body })
    try {
      const create = await findByRole(document.body, 'button', { name: 'Create file' })
      await flushPromises()
      create.click()
      const prompt = await findByRole(document.body, 'dialog', { name: 'New file' })
      await flushPromises()
      await body(prompt, getByRole<HTMLInputElement>(prompt, 'textbox'))
    } finally {
      wrapper.unmount()
    }
  }

  async function confirm(prompt: HTMLElement) {
    getByRole(prompt, 'button', { name: 'OK' }).click()
    await flushPromises()
  }

  test('is filled in, with the cursor in front of it', async () => {
    await withPrompt((_, input) => {
      expect(input).toHaveFocus()
      expect(input.value).toBe('.scm')
      expect([input.selectionStart, input.selectionEnd]).toEqual([0, 0])
      return Promise.resolve()
    })
  })

  test.each([
    ['typed in front of it', 'homework.scm', 'homework.scm'],
    ['typed in front of it, suffix and all', 'homework.scm.scm', 'homework.scm'],
    ['typed over it', 'homework', 'homework.scm'],
    ['with another suffix', 'notes.txt', 'notes.txt'],
  ])('a name %s: %s makes %s', async (_, typed, made) => {
    await withPrompt(async (prompt, input) => {
      fireEvent.input(input, { target: { value: typed } })
      await confirm(prompt)
      expect((await fs.getFileList()).map((f) => f.name)).toEqual([made])
    })
  })

  test.each([
    ['a program', 'lab.scm', '; lab.scm\n\n'],
    ['a text', 'notes.txt', ''],
  ])('%s starts with room to write in', async (_, name, contents) => {
    await withPrompt(async (prompt, input) => {
      fireEvent.input(input, { target: { value: name } })
      await confirm(prompt)
      expect(await fs.loadFile(name)).toBe(contents)
    })
  })

  test.each(['.scm', '', ' '])('is not enough for a name: "%s"', async (typed) => {
    await withPrompt(async (prompt, input) => {
      fireEvent.input(input, { target: { value: typed } })
      await confirm(prompt)
      const alert = await findByRole(document.body, 'dialog')
      expect(alert.textContent).toContain('needs a name')
      expect(await fs.getFileList()).toEqual([])
    })
  })
})
