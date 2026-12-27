import { findByRole, fireEvent, getAllByRole, getByLabelText, getByRole } from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import IdeApp from '../../../src/app/web/components/IdeApp.vue'
import * as FS from '../../../src/fs'
import { initialize } from '../../../src/scamper'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { MockFileSystem } from '../../stubs/mock-file-system'

// What the File menu has for one's account: with a server and without, signed in or not.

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
const ADA = { id: 'u1', name: 'Ada', email: 'ada@example.edu' }
const page = vi.hoisted(() => ({ session: null as object | null }))
vi.mock('../../../src/app/web/server-session', () => ({
  serverSession: () => page.session,
  usesServerFiles: () => false,
  restart: vi.fn(),
}))

await initialize()

let unmount: () => void

beforeEach(() => { installMemoryStorage() })

afterEach(() => {
  unmount()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

/** Opens the File menu of the IDE. @returns what it has for one's account */
async function openFileMenu(session: object | null): Promise<string[]> {
  page.session = session
  FS.setBackend(FS.localBackend(new MockFileSystem()))
  const ide = mount(IdeApp, { attachTo: document.body })
  unmount = () => { ide.unmount() }
  await vi.waitFor(() => {
    expect(document.querySelector<HTMLElement>('.loading')?.style.display).toBe('none')
  })
  getByRole(document.body, 'menuitem', { name: 'File' }).click()
  await flushPromises()
  return getAllByRole(getByRole(document.body, 'menu'), 'menuitem')
    .map((item) => item.textContent)
    .filter((label) => /sign|password/i.test(label))
}

test.each([
  ['without a server', null, []],
  ['on a server without accounts', { methods: { password: false }, user: null }, []],
  ['signed out', { methods: { password: true }, user: null }, ['Sign In…']],
])('%s there is no password to change', async (_, session, expected) => {
  expect(await openFileMenu(session)).toEqual(expected)
})

test('signed in, one can change the password (#920)', async () => {
  expect(await openFileMenu({ client: {}, methods: { password: true }, user: ADA }))
    .toEqual(['Change Password…', 'Sign Out (ada@example.edu)'])
  getByRole(document.body, 'menuitem', { name: 'Change Password…' }).click()
  const dialog = await findByRole(document.body, 'dialog', { name: 'Change your password' })
  expect(dialog.querySelector<HTMLInputElement>('[autocomplete=username]')?.value)
    .toBe('ada@example.edu')
  getByRole(dialog, 'button', { name: 'Cancel' }).click()
  await flushPromises()
  expect(document.body.textContent).not.toContain('Change your password')
})

test('if the session has ended by then, one signs in first', async () => {
  const client = { changePassword: () => Promise.resolve({ error: { status: 401 } }) }
  await openFileMenu({ client, methods: { password: true }, user: ADA })
  getByRole(document.body, 'menuitem', { name: 'Change Password…' }).click()
  const dialog = await findByRole(document.body, 'dialog', { name: 'Change your password' })
  for (const label of [/^Current password/, /^New password \(/, /^New password again/]) {
    fireEvent.input(getByLabelText(dialog, label), { target: { value: 'a password' } })
  }
  getByRole(dialog, 'button', { name: 'Change Password' }).click()
  const signIn = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
  expect(signIn.textContent).toContain('Your session ended')
  expect(document.querySelectorAll('dialog[open]')).toHaveLength(1)
})
