import { flushPromises, mount } from '@vue/test-utils'
import { findByRole, getByRole } from '@testing-library/dom'
import { afterEach, expect, test, vi } from 'vitest'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as FS from '../../src/fs'
import { initialize } from '../../src/scamper'
import { MockFileSystem } from '../stubs/mock-file-system'

vi.mock('../../src/app/web/single-instance', () => ({
  acquireLock: vi.fn(() => Promise.resolve(true)),
  releaseLock: vi.fn(),
  holdsLock: vi.fn(() => true),
}))

vi.mock(
  '../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../stubs/MockCodeMirrorEditor.vue'),
)

vi.mock(
  '../../src/app/web/components/ResultsPane.vue',
  () => import('../stubs/MockResultsPane.vue'),
)

await initialize()

afterEach(() => {
  vi.restoreAllMocks()
  document.body.innerHTML = ''
})

// Closing the IDE stops the program, which is reported as an error, and by then
// the editor that would mark it (#783) is gone. Other tests of the IDE failed on
// a busy machine, where the program they open was still running at the end.
test('the IDE can close while a program is running', async () => {
  const fs = new MockFileSystem()
  await fs.saveFile('loop.scm', '(define loop (lambda () (loop)))\n(loop)')
  FS.setBackend(FS.localBackend(fs))
  const wrapper = mount(IdeApp, { attachTo: document.body })
  await findByRole(document.body, 'button', { name: 'Create file' })
  await flushPromises()

  // Opening a file runs it.
  getByRole(document.body, 'button', { name: 'Open loop.scm' }).click()
  await findByRole(document.body, 'button', { name: 'Stop' })

  expect(() => { wrapper.unmount() }).not.toThrow()
})
