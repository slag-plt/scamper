import { fireEvent, findByRole, getAllByRole, getByRole, queryByRole } from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import AdminApp from '../../../src/app/admin/AdminApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { setAccount } from '../../../src/fs/account'
import { USER } from '../../stubs/file-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { Site } from '../../stubs/site'
import { button, says, status } from '../page'

// The page of administrators (#920), with the server's own routes at the other end. Whoever
// is signed in is Ada, and an administrator here.

const address = vi.hoisted(() => ({ restart: vi.fn() }))
vi.mock('../../../src/app/web/server-session', async (original) => ({
  ...await original<object>(),
  restart: address.restart,
}))

const NOW = new Date('2026-12-27T14:00:00Z')

let site: Site
let unmount: (() => void) | undefined

beforeEach(() => {
  installMemoryStorage()
  site = Site.install()
  vi.useFakeTimers({ toFake: ['Date'], now: NOW })
  const { accounts, projects } = site.stores
  accounts.add(USER, {
    name: 'Ada Lovelace', email: 'ada@example.edu', activeAt: '2026-12-27T13:00:00.000Z',
  })
  accounts.administrators.add(USER)
  accounts.add('cleo', { name: 'Cleo Marsh', email: 'cleo@example.edu', isUnused: true })
  accounts.add('ben', {
    name: 'Ben Ito', email: 'itoben@example.edu', activeAt: '2026-12-06T13:00:00.000Z',
  })
  accounts.add('hart', { name: 'Prof. Hart', email: 'hart@example.edu' })
  projects.instructors.add('hart')
})

afterEach(() => {
  unmount?.()
  unmount = undefined
  Connectivity.stop()
  setAccount(null)
  address.restart.mockClear()
  vi.useRealTimers()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

function openPage() {
  const page = mount(AdminApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
}

/** Opens the page, and waits until it has the accounts. */
async function start() {
  openPage()
  await findByRole(document.body, 'table')
}

const cells = () => getAllByRole(document.body, 'row').slice(1).map((row) =>
  getAllByRole(row, 'cell'))
/** @returns the text of the cells of each row */
const rows = () => cells().map((row) =>
  row.map((cell) => cell.textContent.trim().replace(/\s+/g, ' ')))
/** @returns the name in each row, without the role below it */
const names = () => cells().map(([cell]) => cell.firstChild?.textContent?.trim())

// First, since what a page has found out about a server stays for all of this file.
test('without a server, there are no accounts', async () => {
  site.hasServer = false
  openPage()
  await says('This page needs a server with accounts, and this copy of Scamper has none.')
})

// Each role is there twice, and the width of the window decides which one is visible.
test('has every account, by name', async () => {
  const { projects, documents } = site.stores
  await documents.write(
    { projectId: await projects.scratchOf('ben'), name: 'a.scm' },
    new Uint8Array(3), undefined, 'ben')
  await start()
  expect(rows()).toEqual([
    ['Ada Lovelace Administrator', 'ada@example.edu', 'Administrator', '1 hour ago', '0'],
    ['Ben Ito', 'itoben@example.edu', '', '21 days ago', '1'],
    ['Cleo Marsh', 'cleo@example.edu', '', 'never', '0'],
    ['Prof. Hart Instructor', 'hart@example.edu', 'Instructor', 'not known', '0'],
  ])
  expect(status()).toBe('4 accounts')
})

test('is sorted by the heading that is clicked, and the other way round after that', async () => {
  await start()
  const orderOf = (name: string) =>
    getByRole(document.body, 'columnheader', { name }).getAttribute('aria-sort')
  expect([orderOf('Name'), orderOf('Last active')]).toEqual(['ascending', null])

  button('Last active').click()
  await flushPromises()
  expect([orderOf('Name'), orderOf('Last active')]).toEqual([null, 'ascending'])
  // Those of whom there is no trace first, by name.
  expect(names()).toEqual(['Cleo Marsh', 'Prof. Hart', 'Ben Ito', 'Ada Lovelace'])

  button('Last active').click()
  await flushPromises()
  expect(orderOf('Last active')).toBe('descending')
  expect(names()).toEqual(['Ada Lovelace', 'Ben Ito', 'Cleo Marsh', 'Prof. Hart'])

  button('Role').click()
  await flushPromises()
  expect(names()).toEqual(['Ben Ito', 'Cleo Marsh', 'Ada Lovelace', 'Prof. Hart'])
})

test('finds people by their name or address, and by what they are', async () => {
  await start()
  const search = getByRole(document.body, 'searchbox')
  const find = async (text: string) => {
    fireEvent.input(search, { target: { value: text } })
    await flushPromises()
  }
  const filter = async (audience: string) => {
    fireEvent.change(getByRole(document.body, 'combobox'), { target: { value: audience } })
    await flushPromises()
  }
  button('Name').click()
  await find(' HART')
  expect(names()).toEqual(['Prof. Hart'])
  expect(status()).toBe('1 of 4 accounts')
  await find('itoben')
  expect(names()).toEqual(['Ben Ito'])

  await filter('instructors')
  expect(status()).toBe('Nobody found.')
  expect(queryByRole(document.body, 'table')).toBeNull()
  await find('')
  expect(names()).toEqual(['Prof. Hart'])
  await filter('administrators')
  expect(names()).toEqual(['Ada Lovelace'])
  // As it was sorted before nobody was found.
  await filter('everyone')
  expect(names()).toEqual(['Prof. Hart', 'Cleo Marsh', 'Ben Ito', 'Ada Lovelace'])
})

test('is not for others, who are told so', async () => {
  site.stores.accounts.administrators.delete(USER)
  openPage()
  await says('This page is only for the administrators of this server')
  expect(queryByRole(document.body, 'table')).toBeNull()
  expect(queryByRole(document.body, 'searchbox')).toBeNull()
})

test('has someone sign in first', async () => {
  site.user = null
  openPage()
  const dialog = await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
  expect(dialog.textContent).toContain('Sign in as an administrator.')
  await says('Sign in as an administrator to see the accounts.')
  expect(queryByRole(document.body, 'table')).toBeNull()
})

test('waits for a server that does not answer', async () => {
  vi.spyOn(console, 'warn').mockReturnValue()
  vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] })
  site.isAway = () => true
  openPage()
  await says('The server does not answer at the moment. Scamper keeps trying.')
  site.isAway = () => false
  await vi.advanceTimersByTimeAsync(3000)
  await says('4 accounts')
  expect(queryByRole(document.body, 'alert')).toBeNull()
})

test('says why the server cannot show it', async () => {
  const respond = globalThis.fetch
  vi.stubGlobal('fetch', (input: string | URL, init?: RequestInit) =>
    `${input}`.endsWith('/admin/accounts')
      ? Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 }))
      : respond(input, init))
  openPage()
  await says('Scamper cannot show the accounts. (It broke)')
})

test('hides the accounts once the session has ended, and has someone sign in again', async () => {
  await start()
  site.hasForgotten = true
  window.dispatchEvent(new Event('focus'))
  await says('Your session ended. Sign in to carry on.')
  expect(queryByRole(document.body, 'table')).toBeNull()
  expect(document.body.textContent).not.toMatch(/example\.edu|Loading/)
})

test('hides them from someone who is no administrator any more', async () => {
  await start()
  site.stores.accounts.administrators.delete(USER)
  window.dispatchEvent(new Event('focus'))
  await says('This page is only for the administrators of this server')
  expect(document.body.textContent).not.toContain('example.edu')
})

test('goes on showing them while the server is away', async () => {
  vi.spyOn(console, 'warn').mockReturnValue()
  await start()
  site.isAway = () => true
  window.dispatchEvent(new Event('focus'))
  await says('Not up to date. The server does not answer at the moment.')
  expect(names()).toHaveLength(4)
})
