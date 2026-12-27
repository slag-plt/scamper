import { findByRole, getByRole, queryByRole } from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import ProjectsApp from '../../../src/app/projects/ProjectsApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { setAccount } from '../../../src/fs/account'
import { ServerProjects } from '../../../src/fs/server-projects'
import { FakeLocks } from '../../stubs/locks'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { installStorage, uninstallStorage } from '../../stubs/opfs'
import { Site } from '../../stubs/site'
import { answer, button, says, status } from '../page'

// The section of the Projects page with one's account (#920). Changing the password is
// change-password.test.ts's business, and scrolling that of test/e2e/account.e2e.ts.

let site: Site
let unmount: () => void
/** What was scrolled to. */
let shown: Element[]

beforeEach(() => {
  installMemoryStorage()
  installStorage()
  FakeLocks.install()
  site = Site.install()
  shown = []
  // Which jsdom does not have.
  Element.prototype.scrollIntoView = function (this: Element) { shown.push(this) }
})

afterEach(() => {
  unmount()
  Connectivity.stop()
  setAccount(null)
  window.history.replaceState(null, '', '/')
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  FakeLocks.uninstall()
  uninstallStorage()
  uninstallMemoryStorage()
})

function openPage(hash = '') {
  window.history.replaceState(null, '', `/projects.html${hash}`)
  const page = mount(ProjectsApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
}

const section = () => queryByRole(document.body, 'region', { name: 'Your account' })
const terms = async () => {
  const list = (await findByRole(document.body, 'region', { name: 'Your account' }))
    .querySelectorAll('dt, dd')
  return [...list].map((each) => each.textContent.replace(/\s+/g, ' ').trim())
}

async function rename(typed: string) {
  button('Change name…').click()
  return answer('Change your name', 'Change Name', typed)
}

test('it has the name, the address and the password, and the header leads there', async () => {
  openPage()
  expect(await terms()).toEqual([
    'Name',
    'Ada Change name… Shown to the people you share projects with and to your instructors in ' +
    'labs, and in File History.',
    'Email', 'ada@example.edu You sign in with it. If it has to change, ask an administrator.',
    'Password', 'Change password…',
  ])
  expect(getByRole(document.body, 'link', { name: 'Ada' }).getAttribute('href'))
    .toBe('projects.html#account')
  expect(section()?.id).toBe('account')
  // Not for whoever came for the projects.
  expect(document.activeElement).toBe(document.body)
})

test('an address that leads to it does so once the projects are above it', async () => {
  let goOn = () => { /* not asked yet */ }
  vi.spyOn(ServerProjects.prototype, 'list').mockImplementation(async () => {
    await new Promise<void>((resolve) => { goOn = resolve })
    return []
  })
  openPage('#account')
  // By then it is known who is signed in.
  await findByRole(document.body, 'link', { name: 'Ada' })
  await flushPromises()
  expect(section()).toBeNull()
  goOn()
  await terms()
  expect(document.activeElement).toBe(section())
  expect(shown).toEqual([section()])
})

test('whoever is not signed in is asked to do that, if they came for it', async () => {
  site.user = null
  openPage('#account')
  const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
  expect(dialog.textContent).toContain('Sign in to see your account.')
  await findByRole(document.body, 'table')
  expect(section()).toBeNull()
  // Nobody asks again if they would rather not.
  getByRole(dialog, 'button', { name: 'Not now' }).click()
  expect(window.location.hash).toBe('')
})

test('it is there also if the projects cannot be listed', async () => {
  vi.spyOn(ServerProjects.prototype, 'list').mockRejectedValue(new Error('No list today.'))
  openPage()
  expect((await terms())[0]).toBe('Name')
})

test.each([
  ['signed out', () => { site.user = null }],
  ['on a server without accounts', () => { site.hasAccounts = false }],
])('%s, there is none, and nobody asks', async (_, prepare) => {
  prepare()
  openPage()
  await findByRole(document.body, 'table')
  expect([section(), document.querySelector('dialog[open]')]).toEqual([null, null])
})

test('a new name shows at once, without the spaces around it', async () => {
  openPage()
  await terms()
  await rename('  Ada Lovelace ')
  await vi.waitFor(() => { expect(status()).toBe('Your name is Ada Lovelace now.') })
  expect(site.name).toBe('Ada Lovelace')
  expect((await terms())[1]).toContain('Ada Lovelace Change name…')
  expect(getByRole(document.body, 'link', { name: 'Ada Lovelace' })).toBeDefined()
  // The next dialog begins with it, and no change is none.
  site.isAway = (url) => url.endsWith('/update-user')
  button('Change name…').click()
  await answer('Change your name', 'Change Name')
  await flushPromises()
  expect(document.querySelector('dialog[open]')).toBeNull()
})

test.each([
  ['an empty one', '  ', () => undefined, 'A name has to be 1 to 100 characters long.'],
  ['one that is too long', 'x'.repeat(101), () => undefined,
    'A name has to be 1 to 100 characters long.'],
  ['one that gets no answer', 'Grace', () => {
    site.isAway = (url) => url.endsWith('/update-user')
  }, 'Your name may have changed already'],
])('the name stays, and it says why, after %s', async (_, typed, prepare, why) => {
  openPage()
  await terms()
  prepare()
  await rename(typed)
  expect(await answer('Changing your name did not work', 'OK')).toContain(why)
  expect(site.name).toBe('Ada')
  expect((await terms())[1]).toMatch(/^Ada Change name…/)
})

test('if the session has ended, one signs in first', async () => {
  openPage()
  await terms()
  site.hasForgotten = true
  await rename('Grace')
  await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
  await says('Your session ended.')
  expect(document.querySelectorAll('dialog[open]')).toHaveLength(1)
  expect(site.name).toBe('Ada')
})
