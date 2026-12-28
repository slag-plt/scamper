import { findByRole, fireEvent, getByLabelText, getByRole } from '@testing-library/dom'
import { mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import LabsApp from '../../src/app/labs/LabsApp.vue'
import ProjectsApp from '../../src/app/projects/ProjectsApp.vue'
import IdeApp from '../../src/app/web/components/IdeApp.vue'
import * as Connectivity from '../../src/app/web/connectivity'
import { initializeBackend } from '../../src/app/web/server-session'
import { setAccount } from '../../src/fs/account'
import { initialize } from '../../src/scamper'
import { button } from '../apps/page'
import { FakeLocks } from '../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../stubs/opfs'
import { PASSWORD, Site } from '../stubs/site'

// Regression for issue #955: the server takes the password of someone whose browser blocks
// cookies, but the session is in one. So the page started over with nobody signed in, and did
// not say why.

vi.mock(
  '../../src/app/web/components/CodeMirrorEditor.vue',
  () => import('../stubs/MockCodeMirrorEditor.vue'),
)
vi.mock(
  '../../src/app/web/components/ResultsPane.vue',
  () => import('../stubs/MockResultsPane.vue'),
)
const { restart } = vi.hoisted(() => ({ restart: vi.fn() }))
vi.mock('../../src/app/web/server-session', async (original) => ({
  ...await original<object>(),
  restart,
}))

await initialize()

let site: Site
let unmount: (() => void) | undefined

beforeEach(() => {
  installMemoryStorage()
  installStorage()
  FakeLocks.install()
  site = Site.install()
  site.user = null
  site.keepsCookies = false
})

afterEach(() => {
  unmount?.()
  unmount = undefined
  Connectivity.stop()
  setAccount(null)
  window.history.replaceState(null, '', '/')
  restart.mockClear()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  FakeLocks.uninstall()
  uninstallStorage()
  uninstallMemoryStorage()
})

const signInDialog = () => findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })

/** Signs in with the dialog, as far as sending the password. @returns the dialog */
async function signIn(): Promise<HTMLElement> {
  const dialog = await signInDialog()
  fireEvent.input(getByLabelText(dialog, 'Email'), { target: { value: 'ada@example.edu' } })
  fireEvent.input(getByLabelText(dialog, 'Password'), { target: { value: PASSWORD } })
  getByRole(dialog, 'button', { name: 'Sign in' }).click()
  return dialog
}

describe.each([
  ['the IDE', IdeApp, async () => {
    await vi.waitFor(() => {
      expect(document.querySelector<HTMLElement>('.loading')?.style.display).toBe('none')
    })
    button(/^sign in/i).click()
  }],
  ['the list of projects', ProjectsApp, async () => {
    (await findByRole(document.body, 'button', { name: 'Sign in' })).click()
  }],
  // Which asks by itself.
  ['the labs', LabsApp, signInDialog],
])('signing in on %s', (_, page, askToSignIn) => {
  beforeEach(async () => {
    if (page === IdeApp) await initializeBackend()
    const mounted = mount(page, { attachTo: document.body })
    unmount = () => { mounted.unmount() }
    await askToSignIn()
  })

  test('says that the browser keeps no cookie, and works once it does', async () => {
    const dialog = await signIn()
    await vi.waitFor(() => {
      expect(getByRole(dialog, 'alert').textContent).toContain('allow cookies for this site')
    })
    expect(dialog.hasAttribute('open')).toBe(true)
    expect(restart).not.toHaveBeenCalled()
    // So that the other tabs do not start over either.
    expect(localStorage.getItem('scamper-account-changed')).toBeNull()

    site.keepsCookies = true
    getByRole(dialog, 'button', { name: 'Sign in' }).click()
    await vi.waitFor(() => { expect(restart).toHaveBeenCalledOnce() })
  })

  test('starts over if the server does not say whether there is a session', async () => {
    site.isAway = (url) => url.endsWith('/get-session')
    await signIn()
    await vi.waitFor(() => { expect(restart).toHaveBeenCalledOnce() })
  })
})
