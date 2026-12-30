import { mount } from '@vue/test-utils'
import { findByRole, getByRole } from '@testing-library/dom'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { LiveFiles, MissingCodeError } from '../../../src/app/web/live-files'
import { setBackend, serverBackend } from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import { SCRATCH_PROJECT } from '../../stubs/file-server'
import { LiveServer } from '../../stubs/live-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'

// As after a new release, which does not have the files of the one before.
vi.mock('../../../src/app/web/live-document', () => {
  throw new Error('Failed to fetch dynamically imported module')
})
vi.mock(
  '../../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../../stubs/MockCodeMirrorEditor.vue'),
)
vi.mock(
  '../../../src/app/web/components/ResultsPane.vue',
  () => import('../../stubs/MockResultsPane.vue'),
)
const { restart } = vi.hoisted(() => ({ restart: vi.fn() }))
vi.mock('../../../src/app/web/server-session', () => ({
  serverSession: () => ({
    client: {},
    methods: { password: true },
    user: { id: 'u1', name: 'Ada', email: 'ada@example.edu' },
  }),
  usesServerFiles: () => true,
  restart,
}))

await initialize()

let server: LiveServer

beforeEach(async () => {
  installMemoryStorage()
  server = await LiveServer.start()
  await server.put('lab.scm', 'one')
})

afterEach(async () => {
  Connectivity.stop()
  await server.stop()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

test('a file is not opened if the code to edit it live cannot be loaded', async () => {
  const live = new LiveFiles(server.url, serverBackend(server.url, SCRATCH_PROJECT))
  await expect(live.open('lab.scm')).rejects.toThrow(MissingCodeError)
  expect(live.isCutOff).toBe(false)
})

test('then Scamper offers to load the page again', async () => {
  setBackend(serverBackend(server.url, SCRATCH_PROJECT))
  const ide = mount(IdeApp, { attachTo: document.body })
  for (const [button, times] of [['Not Now', 0], ['Reload', 1]] as const) {
    ;(await findByRole(document.body, 'button', { name: 'Open lab.scm' })).click()
    const dialog = await findByRole(document.body, 'dialog', { name: 'Could not open lab.scm' })
    expect(dialog.textContent).toContain('Reload the page')
    getByRole(dialog, 'button', { name: button }).click()
    await vi.waitFor(() => { expect(restart).toHaveBeenCalledTimes(times) })
    expect(document.querySelector('.save-state')).toBeNull()
  }
  // The project stays the same.
  expect(restart).toHaveBeenCalledWith(true)
  ide.unmount()
})
