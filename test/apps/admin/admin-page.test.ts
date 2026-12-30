import {
  fireEvent,
  findByRole,
  getAllByRole,
  getByRole,
  queryByRole,
  within,
} from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import JSZip from 'jszip'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import AdminApp from '../../../src/app/admin/AdminApp.vue'
import { activeModal, dismissModal } from '../../../src/app/web/composables/use-modals'
import * as Connectivity from '../../../src/app/web/connectivity'
import { setAccount } from '../../../src/fs/account'
import { ANSWER_TIMEOUT_MS } from '../../../src/fs/unreachable'
import { USER } from '../../stubs/file-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { Site } from '../../stubs/site'
import { answer, button, says, status } from '../page'

// The page of administrators (#920), with the server's own routes at the other end. Whoever
// is signed in is Ada, and an administrator here.

const address = vi.hoisted(() => ({ restart: vi.fn(), leaveFor: vi.fn() }))
vi.mock('../../../src/app/web/server-session', async (original) => ({
  ...await original<object>(),
  restart: address.restart,
}))
vi.mock('../../../src/app/web/page-project', async (original) => ({
  ...await original<object>(),
  leaveFor: address.leaveFor,
}))

const NOW = new Date('2026-12-27T14:00:00Z')

let site: Site
let unmount: (() => void) | undefined

beforeEach(() => {
  window.history.replaceState(null, '', '/admin?page=accounts')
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
  address.leaveFor.mockClear()
  while (activeModal.value !== null) dismissModal()
  window.history.replaceState(null, '', '/admin')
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

/** @returns the text of the cells of each row, without the box to tick */
const rows = () => getAllByRole(document.body, 'row').slice(1).map((row) =>
  getAllByRole(row, 'cell').slice(1).map((cell) => cell.textContent.trim().replace(/\s+/g, ' ')))
const names = () => within(getByRole(document.body, 'table')).getAllByRole('link')
  .map((link) => link.textContent)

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
    ['Ada LovelaceAdministrator', 'ada@example.edu', 'Administrator', '1 hour ago', '0'],
    ['Ben Ito', 'itoben@example.edu', '', '21 days ago', '1'],
    ['Cleo Marsh', 'cleo@example.edu', '', 'never', '0'],
    ['Prof. HartInstructor', 'hart@example.edu', 'Instructor', 'not known', '0'],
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
  await says('Scamper cannot show this page. (It broke)')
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

// ---------- changing accounts ----------

/** @returns the dialog with that title, once it is open */
const dialog = (name: string) => findByRole(document.body, 'dialog', { name })

const press = async (name: string | RegExp) => {
  button(name).click()
  await flushPromises()
}

const tick = async (name: string) => {
  getByRole(document.body, 'checkbox', { name: `Select ${name}` }).click()
  await flushPromises()
}

/** @returns the button that has the focus as the dialog with that title opens */
const startOf = async (title: string) =>
  (await dialog(title)).querySelector('[autofocus]')?.textContent.trim()

/** @returns whether one can leave the page, without the browser asking first */
const mayLeave = () => window.dispatchEvent(new Event('beforeunload', { cancelable: true }))

/** @returns the text of each row in the dialog that shows how it went */
const results = () => getAllByRole(getByRole(document.body, 'dialog', { name: /ing (accounts|passwords)$/ }), 'row')
  .slice(1).map((row) => getAllByRole(row, 'cell').map((cell) =>
    cell.textContent.trim().replace(/\s+/g, ' ')))

const passwordOf = (id: string) => site.stores.accounts.passwords.get(id)

/** Has the server fail at some requests: `reply` answers them, or lets the server do so. */
function intercept(reply: (method: string, url: string) => Promise<Response> | undefined) {
  const respond = globalThis.fetch
  vi.stubGlobal('fetch', (input: string | URL, init?: RequestInit) =>
    reply(init?.method ?? 'GET', String(input)) ?? respond(input, init))
}

describe('adding accounts', () => {
  const CLASS = 'dan@example.edu, Dan Oh\ndan@example, Dan\nfinn@example.edu\tFinn\tCS 151\n' +
    'eve@example.edu\tMarsh, Eve\nITOBEN@example.edu, Ben Again\nDan Two\tdan@example.edu\n' +
    `gus@example.edu, ${'Gus'.repeat(40)}\nhal@example.edu, \u202eHal`

  /** Opens the dialog, and writes `text` there. */
  async function write(text: string) {
    await press('Add Accounts…')
    fireEvent.input(getByRole(await dialog('Add accounts'), 'textbox'), { target: { value: text } })
    await flushPromises()
  }

  test('checks every line first, and says which are wrong', async () => {
    await start()
    await write(CLASS)
    button('Add 8 Accounts').focus()
    await press('Add 8 Accounts')
    await says('Nobody is added yet. 6 lines cannot be used:')
    expect(document.activeElement).toBe(button('Add 8 Accounts'))
    const said = within(await dialog('Add accounts')).getAllByRole('listitem')
      .map((item) => item.textContent.trim())
    expect(said).toEqual([
      'Line 2: dan@example, DanThat is not an email address.',
      'Line 3: finn@example.edu\tFinn\tCS 151There are more than two columns: only an address ' +
        'and a name can be here. If the name has a comma, put it in quotes.',
      'Line 5: ITOBEN@example.edu, Ben AgainThere is already an account for itoben@example.edu.',
      'Line 6: Dan Two\tdan@example.edudan@example.edu is there twice.',
      `Line 7: gus@example.edu, ${'Gus'.repeat(40)}A name has to be 1 to 100 characters long.`,
      'Line 8: hal@example.edu, \u202eHalA name cannot have line breaks or hidden characters in it.',
    ])
    expect(site.stores.accounts.accounts.size).toBe(4)

    await press('Remove These Lines')
    await press('Add 2 Accounts')
    await says('Added 2 accounts.')
    expect(results()).toEqual([
      ['Dan Oh dan@example.edu', passwordOf('dan@example.edu')],
      ['Marsh, Eve eve@example.edu', passwordOf('eve@example.edu')],
    ])
  })

  test('keeps someone who is there twice, once without a name', async () => {
    await start()
    await write('dan@example.edu\ndan@example.edu, Dan')
    await press('Add 2 Accounts')
    await says('1 line cannot be used:')
    await press('Remove This Line')
    await press('Add 1 Account')
    await says('Added 1 account.')
  })

  test('adds nobody once it is closed, also while the lines are checked', async () => {
    let answerCheck: (response: Response) => void = () => undefined
    intercept((_, url) => url.endsWith('/check')
      ? new Promise((resolve) => { answerCheck = resolve })
      : undefined)
    await start()
    await write('dan@example.edu, Dan')
    await press('Add 1 Account')
    await says('Checking…')
    await press('Cancel')
    answerCheck(Response.json({ problems: [null] }))
    await flushPromises()
    expect(queryByRole(document.body, 'dialog', { name: 'Adding accounts' })).toBeNull()
    expect(site.stores.accounts.accounts.size).toBe(4)
  })

  test('does not lose the passwords before they are copied', async () => {
    const writeText = vi.fn(() => Promise.reject(new Error('Not allowed')))
    vi.stubGlobal('navigator', { clipboard: { writeText } })
    await start()
    await write('dan@example.edu, =1+1')
    expect(mayLeave()).toBe(true)
    await press('Add 1 Account')
    await says('Added 1 account.')
    expect(mayLeave()).toBe(false)

    // Esc, and then the button.
    const shown = await dialog('Adding accounts')
    expect(shown.dispatchEvent(new Event('cancel', { cancelable: true }))).toBe(false)
    await press('Done')
    expect(await startOf('Close without the passwords?')).toBe('Go Back')
    await answer('Close without the passwords?', 'Go Back')
    await flushPromises()
    await press('Copy')
    expect(shown.textContent).toContain('Your browser did not let Scamper copy them.')
    expect(mayLeave()).toBe(false)

    writeText.mockResolvedValue(undefined as never)
    await press('Copy')
    expect(writeText).toHaveBeenLastCalledWith(
      `Name\tAddress\tPassword\r\n"'=1+1"\tdan@example.edu\t${passwordOf('dan@example.edu')}`)
    expect(mayLeave()).toBe(true)
    await press('Done')
    expect(queryByRole(document.body, 'dialog', { name: 'Adding accounts' })).toBeNull()
    // Which nobody signed in to yet.
    await vi.waitFor(() => { expect(names()).toContain('=1+1') })
    expect(document.body.textContent).not.toContain(passwordOf('dan@example.edu'))
    expect(document.activeElement).toBe(button('Add Accounts…'))
  })

  test('goes on after one that is refused, and shows the passwords of the others', async () => {
    await start()
    await write('dan@example.edu, Dan\neve@example.edu, Eve')
    // Someone else adds one of them between the check and this.
    intercept((method, url) => {
      if (method === 'POST' && url.endsWith('/check')) {
        site.stores.accounts.add('new', { name: 'Dan', email: 'dan@example.edu' })
        return Promise.resolve(Response.json({ problems: [null, null] }))
      }
    })
    await press('Add 2 Accounts')
    await says('Added 1 of 2 accounts.')
    expect(results()).toEqual([
      ['Dan dan@example.edu', 'There is already an account for dan@example.edu.'],
      ['Eve eve@example.edu', passwordOf('eve@example.edu')],
    ])
    // It is somebody else's, who has the password.
    await press('Try Again')
    expect(results()[0][1]).toBe('There is already an account for dan@example.edu.')
    expect(passwordOf('new')).toBeUndefined()
  })

  test('says who may have been added if an answer is lost, and gets a password then', async () => {
    await start()
    await write('dan@example.edu, Dan\neve@example.edu, Eve\nfinn@example.edu, Finn')
    const { accounts } = site.stores
    const create = accounts.create.bind(accounts)
    let isLost = true
    vi.spyOn(accounts, 'create').mockImplementation(async (person) => {
      const password = await create(person, USER)
      // It is made, and then the connection breaks.
      if (isLost && person.name === 'Eve') throw new TypeError('Failed to fetch')
      return password
    })
    await press('Add 3 Accounts')
    await says('Added 1 of 3 accounts.')
    expect(results()).toEqual([
      ['Dan dan@example.edu', passwordOf('dan@example.edu')],
      ['Eve eve@example.edu',
        'No answer, so there may be an account by now. Try again to get its password.'],
      ['Finn finn@example.edu', 'Not done'],
    ])
    const lost = passwordOf('eve@example.edu')
    isLost = false
    await press('Try Again')
    await says('Added 3 accounts.')
    expect(results().map(([, password]) => password)).toEqual(
      ['dan', 'eve', 'finn'].map((name) => passwordOf(`${name}@example.edu`)))
    expect(passwordOf('eve@example.edu')).not.toBe(lost)
  })
})

describe('several accounts at once', () => {
  test('get new passwords, but not those whom one does not see', async () => {
    await start()
    expect(queryByRole(document.body, 'checkbox', { name: 'Select Ada Lovelace' })).toBeNull()
    await tick('Ben Ito')
    await tick('Prof. Hart')
    expect(status()).toBe('2 selected')
    fireEvent.input(getByRole(document.body, 'searchbox'), { target: { value: 'ben' } })
    await flushPromises()
    expect(status()).toBe('1 selected')
    fireEvent.input(getByRole(document.body, 'searchbox'), { target: { value: '' } })
    await flushPromises()

    await press('Reset Passwords…')
    expect(await startOf('Reset 2 passwords?')).toBe('Cancel')
    expect(await answer('Reset 2 passwords?', 'Reset Passwords')).toContain('Ben Ito and Prof. Hart')
    await says('Reset the password of 2 accounts.')
    expect(results()).toEqual([
      ['Ben Ito itoben@example.edu', passwordOf('ben')],
      ['Prof. Hart hart@example.edu', passwordOf('hart')],
    ])
  })

  test('are not deleted twice if one clicks twice, nor if one goes on to something else', async () => {
    const answers: (() => void)[] = []
    intercept((_, url) => url.endsWith('/deletion')
      ? new Promise((resolve) => {
        answers.push(() => { resolve(Response.json(
          { projects: 0, files: 0, labs: 0, labStaff: [], staying: [] })) })
      })
      : undefined)
    const answerAll = async () => {
      for (const each of answers.splice(0)) each()
      await flushPromises()
    }
    await start()
    await tick('Ben Ito')
    await press('Delete…')
    await press('Delete…')
    expect(answers).toHaveLength(1)
    await answerAll()
    await answer('Delete Ben Ito for good?', 'Cancel')
    await flushPromises()
    expect(activeModal.value).toBeNull()

    await press('Delete…')
    await press('Reset Passwords…')
    await answerAll()
    await answer('Reset the password of Ben Ito?', 'Reset Password')
    await says('Reset the password of 1 account.')
    expect(activeModal.value).toBeNull()
    expect(site.stores.accounts.accounts.has('ben')).toBe(true)
  })

  test('are all but the administrators if one ticks all, and are deleted', async () => {
    const { projects, shares } = site.stores
    await projects.scratchOf('ben')
    await projects.create({ id: 'lab', ownerId: 'ben', name: 'Lab 3' })
    await shares.addLink('lab', 'edit')
    const { links } = await shares.sharingOf('lab')
    await shares.follow(USER, links.edit ?? '')
    site.stores.accounts.add('root', { name: 'Root' })
    site.stores.accounts.administrators.add('root')
    await start()
    await says('An administrator cannot be selected')
    expect(queryByRole(document.body, 'checkbox', { name: 'Select Root' })).toBeNull()
    const all = getByRole<HTMLInputElement>(document.body, 'checkbox', { name: 'Select all' })
    await tick('Ben Ito')
    expect(all.indeterminate).toBe(true)
    all.click()
    await flushPromises()
    expect(status()).toBe('3 selected')

    await press('Delete…')
    const meaning = await answer('Delete 3 accounts for good?', 'Delete for Good', '2')
    expect(meaning).toContain('Those are Ben Ito, Cleo Marsh, and Prof. Hart. ' +
      'This also deletes 1 project with 0 files and all their saved versions.')
    expect(meaning).toContain('goes to the first of them: Lab 3 (to Ada Lovelace).')
    await answer(undefined, 'OK')
    await flushPromises()
    expect(site.stores.accounts.accounts.size).toBe(5)

    await press('Delete…')
    await answer('Delete 3 accounts for good?', 'Delete for Good', '3')
    await says('Deleted 3 accounts.')
    expect(results().map(([, result]) => result)).toEqual(['Done', 'Done', 'Done'])
    // There is nothing to lose here.
    expect(mayLeave()).toBe(true)
    await press('Done')
    await vi.waitFor(() => { expect(names()).toEqual(['Ada Lovelace', 'Root']) })
    expect(status()).toBe('2 accounts')
  })
})

test('an address without the account that it is for has the list', async () => {
  window.history.replaceState(null, '', '/admin?account=')
  await start()
  expect(names()).toHaveLength(4)
})

test('leads to the page of an account, and back to the list as it was', async () => {
  await start()
  fireEvent.input(getByRole(document.body, 'searchbox'), { target: { value: 'e' } })
  await flushPromises()
  await press('Address')
  await press('Address')
  const shown = names()
  const link = getByRole(document.body, 'link', { name: 'Ben Ito' })
  expect(link.getAttribute('href')).toBe('/admin?account=ben')
  // Which jsdom does not follow.
  link.addEventListener('click', (event) => { event.preventDefault() })
  link.click()
  unmount?.()
  await start()
  expect(getByRole<HTMLInputElement>(document.body, 'searchbox').value).toBe('e')
  expect(names()).toEqual(shown)
  expect(getByRole(document.body, 'columnheader', { name: 'Address' }).getAttribute('aria-sort'))
    .toBe('descending')
})

/** Opens the page of an account, and waits until it is there. */
async function openAccount(id: string, name: string) {
  window.history.replaceState(null, '', `/admin?account=${id}`)
  openPage()
  await findByRole(document.body, 'heading', { name })
}

describe('the page of an account', () => {
  const facts = () => Object.fromEntries(
    getAllByRole(document.body, 'term').map((term) =>
      [term.textContent, term.nextElementSibling?.textContent]))

  test('says all that there is', async () => {
    const { projects, documents } = site.stores
    const projectId = await projects.scratchOf('ben')
    await documents.write({ projectId, name: 'a.scm' }, new Uint8Array(1536), undefined, 'ben')
    await openAccount('ben', 'Ben Ito')
    expect(facts()).toMatchObject({
      'Address': 'itoben@example.edu', 'Role': 'None', 'Signed in': 'Nowhere', 'Projects': '1',
      'Files': '1 (1.5 KB)', 'Save history': '0 versions of 0 files', 'Id': 'ben',
    })
    expect(facts()['Last active']).toContain('(21 days ago)')
    expect(document.title).toBe('Ben Ito · Scamper')
    await says('scripts/server/user-admin itoben@example.edu on')
  })

  test('renames it, and says who may run labs', async () => {
    await openAccount('ben', 'Ben Ito')
    await press('Rename…')
    await answer('Rename Ben Ito', 'Rename', ' <b>Ben</b> ')
    await says('Ben Ito is now called <b>Ben</b>.')
    await findByRole(document.body, 'heading', { name: '<b>Ben</b>' })
    await press('Make Instructor')
    await vi.waitFor(() => { expect(facts().Role).toBe('Instructor') })
    await press('End Running Labs…')
    expect(await startOf('Should <b>Ben</b> not run labs any more?')).toBe('Cancel')
    expect(await answer('Should <b>Ben</b> not run labs any more?', 'End Running Labs'))
      .toContain('are signed out everywhere')
    await vi.waitFor(() => { expect(facts().Role).toBe('None') })
    await says('<b>Ben</b> may not run labs any more, and is signed out.')
  })

  test('says that an administrator stays signed in without running labs', async () => {
    site.stores.accounts.administrators.add('ben')
    site.stores.projects.instructors.add('ben')
    await openAccount('ben', 'Ben Ito')
    await press('End Running Labs…')
    expect(await answer('Should Ben Ito not run labs any more?', 'End Running Labs'))
      .not.toContain('signed out')
    await says('Ben Ito may not run labs any more.')
  })

  test('changes the address that they sign in with, unless it is taken', async () => {
    const TITLE = 'Change the address of Ben Ito'
    await openAccount('ben', 'Ben Ito')
    await press('Change Address…')
    const field = getByRole<HTMLInputElement>(await dialog(TITLE), 'textbox')
    expect(field.value).toBe('itoben@example.edu')
    // The same one, which changes nothing.
    await answer(TITLE, 'Change Address', ' ItoBen@example.edu')
    await flushPromises()
    expect(status()).toBe('')

    await press('Change Address…')
    await answer(TITLE, 'Change Address', 'cleo@example.edu')
    expect(await answer('Changing the address of Ben Ito did not work', 'OK'))
      .toContain('There is already an account for cleo@example.edu.')
    expect(facts().Address).toBe('itoben@example.edu')

    await press('Change Address…')
    expect(await answer(TITLE, 'Change Address', ' Ben.Ito@Example.edu')).toContain('Tell them')
    await says('Ben Ito signs in as ben.ito@example.edu now.')
    await vi.waitFor(() => { expect(facts().Address).toBe('ben.ito@example.edu') })
    expect(site.stores.log.events).toMatchObject([
      { kind: 'changed-address', actorId: USER, subjectId: 'ben', detail: 'itoben@example.edu' },
    ])
  })

  test('signs them out, and gives them a new password', async () => {
    const signOut = vi.spyOn(site.stores.accounts, 'signOut')
    await openAccount('ben', 'Ben Ito')
    await press('Sign Out Everywhere…')
    expect(await startOf('Sign out Ben Ito everywhere?')).toBe('Cancel')
    await answer('Sign out Ben Ito everywhere?', 'Sign Out Everywhere')
    await says('Ben Ito is signed out everywhere.')
    expect(signOut).toHaveBeenCalledWith('ben', USER)
    await press('Reset Password…')
    await answer('Reset the password of Ben Ito?', 'Reset Password')
    await says('Reset the password of 1 account.')
    expect(results()).toEqual([['Ben Ito itoben@example.edu', passwordOf('ben')]])
  })

  test('deletes it once one has typed the address, and leaves the page', async () => {
    await openAccount('ben', 'Ben Ito')
    await press('Delete…')
    expect(await answer('Delete Ben Ito for good?', 'Delete for Good', 'Ben Ito'))
      .toContain('To go ahead, type their address: itoben@example.edu')
    expect(await answer(undefined, 'OK')).toContain('That is not their address.')
    await flushPromises()
    expect(address.leaveFor).not.toHaveBeenCalled()
    await press('Delete…')
    await answer('Delete Ben Ito for good?', 'Delete for Good', 'itoben@example.edu')
    await vi.waitFor(() => { expect(address.leaveFor).toHaveBeenCalledWith('/admin?page=accounts', 'replace') })
    expect(site.stores.accounts.accounts.has('ben')).toBe(false)
  })

  test('says for whom else the labs go with the account', async () => {
    const { projects, labs, accounts } = site.stores
    projects.instructors.add('ben').add('cleo')
    const lab = await labs.create('hart', 'Lab 3', null)
    await labs.addStaff(lab?.id ?? '', 'ben')
    await openAccount('hart', 'Prof. Hart')
    const meaning = async () => {
      await press('Delete…')
      return answer('Delete Prof. Hart for good?', 'Cancel')
    }
    expect(await meaning()).toContain('This also deletes 1 lab, whose students keep their ' +
      'projects. Ben Ito runs some of those labs too, and will not have them any more. ' +
      'It cannot be undone.')
    await labs.addStaff(lab?.id ?? '', 'cleo')
    expect(await meaning()).toContain('Ben Ito and Cleo Marsh run some of those labs too')
    expect(accounts.accounts.has('hart')).toBe(true)
  })

  test.each([
    ['another administrator', 'ben', 'Ben Ito', 'itoben@example.edu'],
    ['oneself', USER, 'Ada Lovelace', 'ada@example.edu'],
  ])('has no way to shut out %s, and says what has', async (_, id, name, email) => {
    site.stores.accounts.administrators.add(id)
    await openAccount(id, name)
    expect(within(getByRole(document.body, 'main')).getAllByRole('button')
      .map((each) => each.textContent.trim())).toEqual(['Rename…', 'Make Instructor'])
    await says(`scripts/server/user-chpwd ${email}`)
    await says('To change their address or delete the account, use user-chemail or user-delete')
    await says(`scripts/server/user-admin ${email} off`)
    const link = queryByRole(document.body, 'link', { name: 'Your account' })
    expect(link?.getAttribute('href')).toBe(id === USER ? 'projects.html#account' : undefined)
  })

  test('says if there is none', async () => {
    window.history.replaceState(null, '', '/admin?account=nobody')
    openPage()
    await says('There is no such account. It may have been deleted.')
  })

  test('does not keep the name in the title once it is gone', async () => {
    await openAccount('ben', 'Ben Ito')
    expect(document.title).toBe('Ben Ito · Scamper')
    site.stores.accounts.accounts.delete('ben')
    window.dispatchEvent(new Event('focus'))
    await says('There is no such account. It may have been deleted.')
    expect(document.title).toBe('Accounts · Scamper')
  })
})

describe("someone's projects", () => {
  const save = (projectId: string, name: string, contents: string | Uint8Array<ArrayBuffer>) =>
    site.stores.documents.write({ projectId, name },
      typeof contents === 'string' ? new TextEncoder().encode(contents) : contents,
      undefined, 'ben')
  const looks = () => site.stores.log.events.filter(({ kind }) => kind === 'looked-at-project')
  const looked = { kind: 'looked-at-project', actorId: USER, subjectId: 'ben', name: 'Essay' }

  /** What the browser was given to download. */
  let downloads: { name: string; contents: Blob }[]

  // Ben has Scratch, an essay that Cleo may edit and Ada may view, and part of a lab. Cleo
  // lets him edit her notes.
  beforeEach(async () => {
    const { projects, shares, labs } = site.stores
    const share = async (id: string, access: 'edit' | 'view', userId: string) => {
      await shares.addLink(id, access)
      await shares.follow(userId, (await shares.sharingOf(id)).links[access] ?? '')
    }
    await save(await projects.scratchOf('ben'), 'a.scm', '(+ 1 2)')
    await projects.create({ id: 'essay', ownerId: 'ben', name: 'Essay' })
    await share('essay', 'edit', 'cleo')
    await share('essay', 'view', USER)
    await save('essay', 'main.scm', '(display "hello")')
    await save('essay', 'data/list.csv', 'a,b')
    await save('essay', 'data/cat.png', new Uint8Array([0x89, 0x50, 0xff]))
    await save('essay', 'ideas/.folder', '')
    const lab = await labs.create('hart', 'Lab 3', null)
    await labs.start('ben', lab?.link ?? '')
    await projects.create({ id: 'notes', ownerId: 'cleo', name: 'Notes' })
    await share('notes', 'edit', 'ben')

    downloads = []
    const contents = new Map<string, Blob>()
    URL.createObjectURL = vi.fn((blob: Blob) => {
      const url = `blob:mock/${contents.size}`
      contents.set(url, blob)
      return url
    })
    URL.revokeObjectURL = vi.fn()
    vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(
      function (this: HTMLAnchorElement) {
        downloads.push({ name: this.download, contents: contents.get(this.href) ?? new Blob() })
      })
  })

  async function openProject(id: string, name: string) {
    window.history.replaceState(null, '', `/admin?account=ben&project=${id}`)
    openPage()
    await findByRole(document.body, 'heading', { name })
  }

  const list = () => getByRole(document.body, 'list', { name: 'Files' })
  const files = () => within(list()).getAllByRole('button').map((each) =>
    (each.getAttribute('aria-current') === 'true' ? '> ' : '') + each.textContent)
  const showsText = (name: string, text: string) => vi.waitFor(() => {
    expect(getByRole(document.body, 'textbox', { name: `${name}, only to look at` }).textContent)
      .toBe(text)
  })

  // Who has it is there twice, and the width of the window decides which one is visible.
  test('are on the page of the account, but not what others share with them', async () => {
    const ESSAY = `cleo (may edit) and ${USER} (may view)`
    await openAccount('ben', 'Ben Ito')
    const rows = getAllByRole(getByRole(document.body, 'table'), 'row').slice(1)
      .map((row) => getAllByRole(row, 'cell').map((cell) =>
        cell.textContent.trim().replace(/\s+/g, ' ')))
    expect(rows).toHaveLength(3)
    expect(rows).toEqual(expect.arrayContaining([
      ['Scratch1 file', 'Nobody', '1', 'just now'],
      // In memory, people in projects are called by their ids.
      [`Essay${ESSAY} · 3 files`, ESSAY, '3', 'just now'],
      ['Lab 3From Lab 3, seen by hart · 0 files', 'NobodyFrom Lab 3, seen by hart', '0',
        'just now'],
    ]))
    await says('Only those that Ben Ito owns.')
    expect(getByRole(document.body, 'link', { name: 'Essay' }).getAttribute('href'))
      .toBe('/admin?account=ben&project=essay')
    expect(looks()).toEqual([])
  })

  test('are not there for someone who has none', async () => {
    await openAccount('hart', 'Prof. Hart')
    await says('No projects yet.')
    expect(queryByRole(document.body, 'button', { name: 'Download All as Zip' })).toBeNull()
  })

  test('can be opened, to look at the files as they are stored', async () => {
    await openProject('essay', 'Essay')
    await showsText('main.scm', '(display "hello")')
    expect(files()).toEqual(['data/cat.png', 'data/list.csv', '> main.scm'])
    expect(document.title).toBe('Essay · Ben Ito · Scamper')
    await says(`Also has it: cleo (may edit) and ${USER} (may view)`)
    await says('Folders without files: ideas')
    await says('Ben Ito is not told that you look at them')
    expect(getByRole(document.body, 'link', { name: 'Ben Ito' }).getAttribute('href'))
      .toBe('/admin?account=ben')
    expect(getByRole(document.body, 'textbox').getAttribute('aria-readonly')).toBe('true')

    getByRole(list(), 'button', { name: 'data/list.csv' }).click()
    await showsText('data/list.csv', 'a,b')
    // It keeps to that one, and has what is stored by the time that one comes back.
    await save('essay', 'data/list.csv', 'a,b,c')
    await save('essay', 'new.scm', '1')
    window.dispatchEvent(new Event('focus'))
    await showsText('data/list.csv', 'a,b,c')
    expect(files()).toEqual(['data/cat.png', '> data/list.csv', 'main.scm', 'new.scm'])
    // One look, for as long as nobody comes back an hour later.
    expect(looks()).toMatchObject([looked])
  })

  test('are there again after a request that got lost', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'], shouldAdvanceTime: true })
    site.isAway = (url) => url.endsWith('/main.scm')
    await openProject('essay', 'Essay')
    await says('This cannot be shown at the moment.')
    await says('Not up to date. The server does not answer at the moment. Scamper keeps trying.')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await showsText('main.scm', '(display "hello")')
    expect(queryByRole(document.body, 'alert')).toBeNull()

    // Also for one that is chosen, or if there is no answer at all.
    site.isAway = (url) => url.endsWith('list.csv')
    site.isSilent = true
    getByRole(list(), 'button', { name: 'data/list.csv' }).click()
    await vi.advanceTimersByTimeAsync(ANSWER_TIMEOUT_MS * 2)
    await says('Not up to date. The server does not answer at the moment.')
    site.isAway = () => false
    await vi.advanceTimersByTimeAsync(3000)
    await showsText('data/list.csv', 'a,b')
    expect(queryByRole(document.body, 'alert')).toBeNull()
  })

  test('are gone if the session ends before one chooses the next', async () => {
    await openProject('essay', 'Essay')
    await showsText('main.scm', '(display "hello")')
    site.hasForgotten = true
    getByRole(list(), 'button', { name: 'data/list.csv' }).click()
    await says('Your session ended. Sign in to carry on.')
    expect(document.body.textContent).not.toMatch(/Essay|list\.csv/)
  })

  test('say so of a file that is not text, which one can download', async () => {
    await openProject('essay', 'Essay')
    await showsText('main.scm', '(display "hello")')
    getByRole(list(), 'button', { name: 'data/cat.png' }).click()
    await says('data/cat.png is not text. You can download it.')
    await press('Download data/cat.png')
    await says('Downloaded data/cat.png.')
    expect(downloads.map(({ name }) => name)).toEqual(['cat.png'])
    const [{ contents }] = downloads
    expect(contents.type).toBe('application/octet-stream')
    expect(new Uint8Array(await contents.arrayBuffer())).toEqual(
      new Uint8Array([0x89, 0x50, 0xff]))
  })

  test.each(['notes', 'nothing'])('are not at an address with %s', async (id) => {
    window.history.replaceState(null, '', `/admin?account=ben&project=${id}`)
    openPage()
    await says('There is no such project of Ben Ito. It may have been deleted.')
    expect(looks()).toEqual([])
  })

  test('are all in one zip, with a folder for each', async () => {
    await site.stores.projects.create({ id: 'again', ownerId: 'ben', name: 'essay' })
    await save('again', 'main.scm', 'another')
    await openAccount('ben', 'Ben Ito')
    await press('Download All as Zip')
    await says('Downloaded the files of Ben Ito.')
    expect(document.body.textContent).not.toContain('5 of 5 files')
    expect(downloads.map(({ name }) => name)).toEqual(['scamper-Ben Ito-2026-12-27.zip'])
    const zip = await JSZip.loadAsync(await downloads[0].contents.arrayBuffer())
    const essays = Object.keys(zip.files).filter((name) => /^essay/i.test(name)).sort()
    // Which of the two comes first depends on when they changed.
    const [one, two] = essays.includes('Essay/') ? ['Essay', 'essay (2)'] : ['Essay (2)', 'essay']
    expect(essays).toEqual([
      `${one}/`, `${one}/data/`, `${one}/data/cat.png`, `${one}/data/list.csv`,
      `${one}/ideas/`, `${one}/main.scm`, `${two}/`, `${two}/main.scm`,
    ].sort())
    expect(await zip.file(`${one}/main.scm`)?.async('string')).toBe('(display "hello")')
    expect(await zip.file(`${two}/main.scm`)?.async('string')).toBe('another')
    expect(await zip.file('Scratch/a.scm')?.async('string')).toBe('(+ 1 2)')
    expect(zip.files).toHaveProperty(['Lab 3/'])
    expect(Object.keys(zip.files).join()).not.toMatch(/Notes|\.folder/)
    expect(site.stores.log.events.filter(({ kind }) => kind === 'took-files'))
      .toMatchObject([{ actorId: USER, subjectId: 'ben' }])
    expect(looks()).toEqual([])
  })

  test('are in one zip at a time, which nothing else waits for', async () => {
    await openAccount('ben', 'Ben Ito')
    let answerNow = () => { /* nobody has asked */ }
    intercept((_, url) => url.endsWith('/main.scm')
      ? new Promise((resolve) => { answerNow = () => { resolve(new Response('late')) } })
      : undefined)
    await press('Download All as Zip')
    await says('Making a zip of the files of Ben Ito…')
    await vi.waitFor(() => { expect(document.body.textContent).toMatch(/\d of 4 files/) })
    await press('Download All as Zip')
    await press('Rename…')
    await answer('Rename Ben Ito', 'Rename', 'Ben')
    await says('Ben Ito is now called Ben.')
    await findByRole(document.body, 'heading', { name: 'Ben' })
    expect(downloads).toEqual([])
    await vi.waitFor(() => {
      answerNow()
      expect(downloads).toHaveLength(1)
    })
    await flushPromises()
    expect(site.stores.log.events.filter(({ kind }) => kind === 'took-files')).toHaveLength(1)
    expect(downloads).toHaveLength(1)
  })

  test('are not in half a zip if one file cannot be read', async () => {
    vi.spyOn(console, 'warn').mockReturnValue()
    await openAccount('ben', 'Ben Ito')
    site.isAway = (url) => url.endsWith('/main.scm')
    await press('Download All as Zip')
    expect(await answer('Making a zip of the files of Ben Ito did not work', 'OK'))
      .toContain('Could not read "main.scm"')
    expect(downloads).toEqual([])
    expect(document.body.textContent).not.toContain('of 4 files')
    site.isAway = () => false
    await vi.waitFor(async () => {
      await press('Download All as Zip')
      expect(downloads).toHaveLength(1)
    })
  })
})

describe.each([
  ['is no administrator any more', () => { site.stores.accounts.administrators.delete(USER) },
    'This page is only for the administrators of this server'],
  ['is not signed in any more', () => { site.hasForgotten = true }, 'Your session ended.'],
])('nothing stays for someone who %s', (_, lose, message) => {
  const isGone = async () => {
    await says(message)
    await flushPromises()
    expect(document.body.textContent).not.toMatch(/example\.edu|Ben|Dan/)
    for (const password of site.stores.accounts.passwords.values()) {
      expect(document.body.textContent).not.toContain(password)
    }
    expect(mayLeave()).toBe(true)
  }

  test('while they add accounts', async () => {
    await start()
    await press('Add Accounts…')
    fireEvent.input(getByRole(await dialog('Add accounts'), 'textbox'),
      { target: { value: 'dan@example.edu, Dan' } })
    await flushPromises()
    lose()
    await press('Add 1 Account')
    await isGone()
  })

  test('while they look at a file', async () => {
    const { projects, documents } = site.stores
    const projectId = await projects.scratchOf('ben')
    await documents.write(
      { projectId, name: 'Ben.scm' }, new TextEncoder().encode('Ben 1'), undefined, 'ben')
    window.history.replaceState(null, '', `/admin?account=ben&project=${projectId}`)
    openPage()
    await says('Ben 1')
    lose()
    window.dispatchEvent(new Event('focus'))
    await isGone()
  })

  test('while the passwords are made', async () => {
    await start()
    await press('Add Accounts…')
    fireEvent.input(getByRole(await dialog('Add accounts'), 'textbox'),
      { target: { value: 'dan@example.edu, Dan\neve@example.edu, Eve\nfinn@example.edu, Finn' } })
    await flushPromises()
    const { accounts } = site.stores
    const create = accounts.create.bind(accounts)
    vi.spyOn(accounts, 'create').mockImplementation((person) => {
      lose()
      return create(person, USER)
    })
    await press('Add 3 Accounts')
    await isGone()
    expect(accounts.passwords.size).toBe(1)

    // They come back, which loads the page again, and once more after that.
    const DONE = 'You were interrupted. Added 1 of 3 accounts. If you did not keep the ' +
      'passwords, reset them to get new ones.'
    site.hasForgotten = false
    accounts.administrators.add(USER)
    unmount?.()
    await start()
    await says(DONE)
    unmount?.()
    await start()
    expect(document.body.textContent).not.toContain(DONE)
  })

  test('while they are asked whether to delete someone', async () => {
    await start()
    await tick('Ben Ito')
    await press('Delete…')
    await dialog('Delete Ben Ito for good?')
    lose()
    window.dispatchEvent(new Event('focus'))
    await isGone()
    expect(site.stores.accounts.accounts.has('ben')).toBe(true)
  })

  test('while they rename someone', async () => {
    window.history.replaceState(null, '', '/admin?account=ben')
    openPage()
    await findByRole(document.body, 'heading', { name: 'Ben Ito' })
    lose()
    await press('Rename…')
    await answer('Rename Ben Ito', 'Rename', 'Dan')
    await isGone()
  })
})
