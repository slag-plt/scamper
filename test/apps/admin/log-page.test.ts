import { findByRole, fireEvent, getAllByRole, getByRole, queryByRole } from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import AdminApp from '../../../src/app/admin/AdminApp.vue'
import { queryFor, renewed } from '../../../src/app/admin/log-view'
import { GROUPS, kindsOf, sentenceOf } from '../../../src/app/admin/sentences'
import * as Connectivity from '../../../src/app/web/connectivity'
import { setAccount } from '../../../src/fs/account'
import type { EventKind, LogEntry, LogPart } from '../../../src/fs/admin'
import { USER } from '../../stubs/file-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { Site } from '../../stubs/site'
import { button, says, status } from '../page'

// The log on the page of administrators (#920), with the server's own routes at the other
// end. Whoever is signed in is Ada, and an administrator here.

const NOW = new Date(2026, 11, 27, 14, 5)

let site: Site
let unmount: (() => void) | undefined

beforeEach(() => {
  installMemoryStorage()
  site = Site.install()
  vi.useFakeTimers({ toFake: ['Date'], now: NOW })
  const { accounts } = site.stores
  accounts.add(USER, { name: 'Ada Lovelace', email: 'ada@example.edu' })
  accounts.administrators.add(USER)
  accounts.add('ben', { name: 'Ben Ito', email: 'itoben@example.edu' })
  accounts.add('hart', { name: 'Prof. Hart', email: 'hart@example.edu' })
})

afterEach(() => {
  unmount?.()
  unmount = undefined
  Connectivity.stop()
  setAccount(null)
  window.history.replaceState(null, '', '/admin')
  vi.useRealTimers()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

/** Notes something that happened at `at`. */
async function noteAt(at: Date, ...[event]: Parameters<typeof site.stores.log.note>) {
  vi.setSystemTime(at)
  await site.stores.log.note(event)
  vi.setSystemTime(NOW)
}

const signIns = async (count: number, at: Date) => {
  for (let i = 0; i < count; i++) await noteAt(at, { kind: 'signed-in', actorId: 'ben' })
}

/** Opens the page, and waits until it has the log. */
async function start(query = '') {
  window.history.replaceState(null, '', `/admin?page=log${query}`)
  const page = mount(AdminApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
  await findByRole(document.body, 'combobox', { name: 'About what' })
  await vi.waitFor(() => { expect(status()).not.toBe('Loading…') })
}

const text = (element: Element) => element.textContent.trim().replace(/\s+/g, ' ')

/** @returns each heading of a day, and each entry as its time and what it says */
const shown = () =>
  [...document.body.querySelectorAll('section h2, section li')].map((each) => text(each))

async function choose(select: string, option: string) {
  const box = getByRole<HTMLSelectElement>(document.body, 'combobox', { name: select })
  const { value } = getByRole<HTMLOptionElement>(box, 'option', { name: option })
  fireEvent.change(box, { target: { value } })
  await flushPromises()
  await vi.waitFor(() => { expect(status()).not.toBe('Loading…') })
}

test('has what people did under the day, the newest first', async () => {
  await noteAt(new Date(2025, 11, 30, 9, 0), { kind: 'signed-in', actorId: 'ben' })
  await noteAt(new Date(2026, 11, 26, 23, 59),
    { kind: 'link-made', actorId: 'hart', name: 'Essay', detail: 'edit' })
  await noteAt(new Date(2026, 11, 27, 0, 1),
    { kind: 'joined', actorId: 'ben', subjectId: 'hart', name: 'Essay', detail: 'edit' })
  await noteAt(new Date(2026, 11, 27, 14, 4), { kind: 'password-reset', subjectId: 'ben' })
  await start()
  expect(shown()).toEqual([
    'Today',
    '2:04pmSomeone on the server reset the password of Ben Ito',
    '12:01amBen Ito joined Essay of Prof. Hart, to edit',
    'Dec 26',
    '11:59pmProf. Hart made a link to Essay, to edit',
    'Dec 30 2025',
    '9:00amBen Ito signed in',
  ])
  expect(status()).toBe('4 entries')
  expect(document.title).toBe('Log · Scamper')
  const links = getAllByRole(getAllByRole(document.body, 'listitem')[1], 'link')
  expect(links.map((link) => link.getAttribute('href')))
    .toEqual(['/admin?account=ben', '/admin?account=hart'])
})

test('a name does not turn around what is beside it', async () => {
  await noteAt(NOW, { kind: 'lab-left', actorId: 'ben', subjectId: 'hart', name: 'מעבדה 3' })
  await start()
  expect([...document.body.querySelectorAll('li bdi')].map(text))
    .toEqual(['Ben Ito', 'מעבדה 3', 'Prof. Hart'])
})

test('shows names as text, and the address of whoever shares theirs', async () => {
  const { accounts, log } = site.stores
  accounts.add('mallory', { name: 'Ben Ito', email: 'mallory@example.edu' })
  accounts.add('eve', { name: '<img src=x onerror=alert(1)>', email: 'eve@example.edu' })
  await log.note({ kind: 'left', actorId: 'mallory', subjectId: 'eve', name: '<b>{subject}</b>' })
  await start()
  expect(shown().at(-1)).toBe('2:05pmBen Ito (mallory@example.edu) left <b>{subject}</b> of ' +
    '<img src=x onerror=alert(1)>')
  expect(document.querySelector('main img')).toBeNull()
})

test('shows only what one chooses, which its address has for the next time', async () => {
  await noteAt(new Date(2026, 11, 1), { kind: 'left', actorId: 'ben', subjectId: 'hart', name: 'A' })
  await noteAt(new Date(2026, 11, 21), { kind: 'left', actorId: 'ben', subjectId: 'hart', name: 'B' })
  await noteAt(new Date(2026, 11, 27), { kind: 'left', actorId: 'ben', subjectId: USER, name: 'C' })
  await noteAt(NOW, { kind: 'lab-made', actorId: 'hart', name: 'Lab 3' })
  await start()
  expect(status()).toBe('4 entries')
  await choose('About what', 'Sharing')
  expect(status()).toBe('3 entries')
  await choose('Since when', 'Last 7 days')
  expect(status()).toBe('2 entries')
  await choose('By or about whom', 'Prof. Hart (hart@example.edu)')
  expect(shown()).toEqual(['Dec 21', '12:00amBen Ito left B of Prof. Hart'])
  expect(status()).toBe('1 entry')
  expect(window.location.search).toBe('?page=log&about=Sharing&person=hart&days=7')

  unmount?.()
  await start('&about=Sharing&person=hart&days=7')
  expect(shown()).toHaveLength(2)
  await choose('Since when', 'Today')
  expect(status()).toBe('Nothing found.')
  await choose('By or about whom', 'Anyone')
  await choose('About what', 'Everything')
  expect(shown()).toEqual(['Today', '2:05pmProf. Hart made the lab Lab 3',
    '12:00amBen Ito left C of Ada Lovelace'])
  expect(window.location.search).toBe('?page=log&days=1')
})

test('makes nothing of an address that makes no sense', async () => {
  await signIns(1, NOW)
  await start('&about=toString&days=-1&person=')
  expect(status()).toBe('1 entry')
  await choose('By or about whom', 'Ben Ito (itoben@example.edu)')
  unmount?.()
  await start('&person=nobody')
  expect(status()).toBe('Nothing found.')
  expect(getByRole<HTMLSelectElement>(document.body, 'combobox', { name: 'By or about whom' })
    .selectedOptions[0].text).toBe('Someone who has no account')
})

/** Holds back the answers to what `isLate` asks for. @returns what lets go of all of them */
function holdBack(isLate: (url: string) => boolean): () => Promise<void> {
  const respond = globalThis.fetch
  let letGo: () => void = () => undefined
  const gate = new Promise<void>((resolve) => { letGo = resolve })
  vi.stubGlobal('fetch', async (input: string | URL, init?: RequestInit) => {
    const answer = await respond(input, init)
    if (isLate(String(input))) await gate
    return answer
  })
  return async () => {
    letGo()
    await flushPromises()
  }
}

const comeBack = async () => {
  window.dispatchEvent(new Event('focus'))
  await flushPromises()
}

test('an answer that comes after one has chosen something else is not shown', async () => {
  await noteAt(NOW, { kind: 'lab-made', actorId: 'hart', name: 'Lab 3' })
  await noteAt(NOW, { kind: 'signed-in', actorId: 'ben' })
  await start()
  const letGo = holdBack((url) => url.includes('kind=lab-made'))
  fireEvent.change(getByRole(document.body, 'combobox', { name: 'About what' }),
    { target: { value: 'Labs' } })
  await flushPromises()
  await choose('About what', 'Sign-ins')
  expect(shown()).toEqual(['Today', '2:05pmBen Ito signed in'])
  await letGo()
  expect(shown()).toEqual(['Today', '2:05pmBen Ito signed in'])
})

test('of two answers about the newest entries, that to the last question counts', async () => {
  await signIns(1, NOW)
  await start()
  let count = 0
  const letGo = holdBack((url) => url.includes('/admin/log') && ++count === 1)
  await comeBack()
  await noteAt(NOW, { kind: 'lab-made', actorId: 'hart', name: 'Lab 3' })
  await comeBack()
  expect(status()).toBe('2 entries')
  await letGo()
  expect(status()).toBe('2 entries')
})

test('says nothing of its entries while there is no answer at first', async () => {
  await signIns(1, NOW)
  site.isAway = (url) => url.includes('/admin/log')
  await start()
  expect(status()).toBe('')
  await says('The server does not answer at the moment.')
  site.isAway = () => false
  await comeBack()
  expect(status()).toBe('1 entry')
})

test('a day that is over falls out of the last seven', async () => {
  await signIns(1, new Date(2026, 11, 21, 9, 0))
  await signIns(1, new Date(2026, 11, 26, 9, 0))
  await start('&days=7')
  expect(status()).toBe('2 entries')
  vi.setSystemTime(new Date(2026, 11, 28, 9, 0))
  await comeBack()
  expect(shown()).toEqual(['Dec 26', '9:00amBen Ito signed in'])
})

describe('older entries', () => {
  const FIRST = new Date(2026, 11, 1)

  test('leave the focus where it is by the time that they come', async () => {
    await signIns(150, NOW)
    await start()
    const letGo = holdBack((url) => url.includes('before='))
    button('Show Older').focus()
    button('Show Older').click()
    const about = getByRole(document.body, 'combobox', { name: 'About what' })
    about.focus()
    await letGo()
    await vi.waitFor(() => { expect(status()).toBe('150 entries') })
    expect(document.activeElement).toBe(about)
  })

  test('come when one asks for them, until there are no more', async () => {
    await signIns(1, FIRST)
    await signIns(149, NOW)
    await start()
    expect(status()).toBe('The newest 100 entries')
    const more = button('Show Older')
    more.focus()
    more.click()
    more.click()
    await vi.waitFor(() => { expect(status()).toBe('150 entries') })
    expect(shown()).toHaveLength(152)
    expect(shown().slice(-2)).toEqual(['Dec 1', '12:00amBen Ito signed in'])
    expect(queryByRole(document.body, 'button', { name: 'Show Older' })).toBeNull()
    expect(document.activeElement?.textContent.trim()).toBe('That is all. Entries are kept for a year.')

    // Coming back keeps them, below what is new.
    await noteAt(NOW, { kind: 'lab-made', actorId: 'hart', name: 'Lab 3' })
    window.dispatchEvent(new Event('focus'))
    await vi.waitFor(() => { expect(status()).toBe('151 entries') })
    expect(shown()[1]).toBe('2:05pmProf. Hart made the lab Lab 3')
  })

  test('can be asked for again if there is no answer', async () => {
    await signIns(150, NOW)
    await start()
    site.isAway = (url) => url.includes('before=')
    button('Show Older').click()
    await says('That did not work. Try again.')
    expect(status()).toBe('The newest 100 entries')
    site.isAway = () => false
    button('Show Older').click()
    await vi.waitFor(() => { expect(status()).toBe('150 entries') })
    expect(document.body.textContent).not.toContain('That did not work.')
  })
})

test('nobody else sees any of it, also once their session or their role ends', async () => {
  await site.stores.log.note({ kind: 'lab-made', actorId: 'hart', name: 'Lab 3' })
  site.stores.accounts.administrators.clear()
  window.history.replaceState(null, '', '/admin?page=log')
  const page = mount(AdminApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
  await says('This page is only for the administrators of this server')
  expect(document.body.textContent).not.toContain('Lab 3')

  site.stores.accounts.administrators.add(USER)
  window.dispatchEvent(new Event('focus'))
  await says('made the lab Lab 3')

  // Which the page finds out as it asks for something else.
  site.stores.accounts.administrators.clear()
  fireEvent.change(getByRole(document.body, 'combobox', { name: 'Since when' }),
    { target: { value: '7' } })
  await says('This page is only for the administrators of this server')
  expect(document.body.textContent).not.toContain('Lab 3')

  site.stores.accounts.administrators.add(USER)
  window.dispatchEvent(new Event('focus'))
  await says('made the lab Lab 3')
  site.hasForgotten = true
  fireEvent.change(getByRole(document.body, 'combobox', { name: 'Since when' }),
    { target: { value: '' } })
  await findByRole(document.body, 'dialog', { name: 'Sign in to Scamper' })
  expect(document.body.textContent).not.toContain('Lab 3')
})

test('is one click away from the other pages, and from each account', async () => {
  const links = () => getAllByRole(getByRole(document.body, 'navigation', { name: 'Administration' }), 'link')
    .map((link) => [text(link), link.getAttribute('href'), link.getAttribute('aria-current')])
  const linksOn = (page: string) => ['Overview', 'Accounts', 'Log', 'Database'].map((name) =>
    [name, `/admin?page=${name.toLowerCase()}`, name === page ? 'page' : null])
  await start()
  expect(links()).toEqual(linksOn('Log'))

  unmount?.()
  window.history.replaceState(null, '', '/admin?account=ben')
  const page = mount(AdminApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
  const link = await findByRole(document.body, 'link', { name: 'Their entries in the log' })
  expect(link.getAttribute('href')).toBe('/admin?page=log&person=ben')
  expect(links()).toEqual(linksOn('none'))
})

// ---------- without the page ----------

const entry = (kind: EventKind, rest: Partial<LogEntry> = {}): LogEntry => ({
  id: 1, at: NOW.toISOString(), kind,
  actor: { id: 'ada', name: 'Ada', email: '' }, subject: { id: 'ben', name: 'Ben', email: '' },
  name: 'New', detail: 'Old', ...rest,
})

const wordsOf = (each: LogEntry) => sentenceOf(each).map((piece) =>
  typeof piece === 'string' ? piece : 'called' in piece ? `"${piece.called}"` : piece.name).join('')

test.each([
  [entry('account-renamed'), 'Ada renamed Ben from "Old" to "New"'],
  [entry('link-made', { detail: 'view' }), 'Ada made a link to "New", to view'],
  [entry('own-name-changed', { actor: null, subject: null, name: null, detail: null }),
    'Someone whose account is deleted changed their own name from (deleted) to (deleted)'],
  [entry('project-passed-on'), 'Ada passed "New" on to Ben'],
  [entry('changed-address', { name: null, detail: 'itoben@example.edu' }),
    'Ada changed the address of Ben, which was "itoben@example.edu"'],
  [entry('looked-at-project'), 'Ada looked at "New" of Ben'],
  [entry('took-files'), 'Ada downloaded all files of Ben'],
  [entry('member-removed', { subject: null }),
    'Ada removed someone whose account is deleted from "New"'],
  [entry('account-deleted', { actor: 'script', subject: null, name: 'cleo@example.edu' }),
    'Someone on the server deleted the account "cleo@example.edu"'],
  [entry('sign-in-failed', { actor: null, name: null, detail: '1' }),
    'Someone typed a wrong password for Ben'],
  [entry('sign-in-failed', { actor: null, name: null, detail: '100' }),
    'Someone typed 100 wrong passwords in a row for Ben'],
  [entry('from-the-future' as EventKind), 'Ada from-the-future'],
])('an entry %# is a sentence', (each, sentence) => {
  expect(wordsOf(each)).toBe(sentence)
})

test('every kind belongs to one group, and leaves nothing in brackets', () => {
  const kinds = GROUPS.flatMap(kindsOf)
  expect(new Set(kinds).size).toBe(kinds.length)
  for (const kind of kinds) {
    expect(wordsOf(entry(kind as EventKind)), kind).toMatch(/^Ada [a-z][^{}]+$/)
  }
})

test('a period is of whole days, the last of which is today', () => {
  const sinceOf = (days: string) => queryFor({ about: '', person: '', days }, NOW).since
  expect(sinceOf('')).toBeUndefined()
  expect(sinceOf('1')).toBe(new Date(2026, 11, 27).toISOString())
  expect(sinceOf('30')).toBe(new Date(2026, 10, 28).toISOString())
})

test('entries that were asked for again replace the rest if some could be missing, or too old', () => {
  const part = (ids: number[], hasMore: boolean): LogPart =>
    ({ entries: ids.map((id) => entry('signed-in', { id })), hasMore })
  const idsOf = ({ entries, hasMore }: LogPart) => [entries.map(({ id }) => id), hasMore]
  expect(idsOf(renewed(part([4, 3, 2, 1], false), part([6, 5, 4, 3], true))))
    .toEqual([[6, 5, 4, 3, 2, 1], false])
  expect(idsOf(renewed(part([4, 3, 2, 1], false), part([5, 4, 3], false))))
    .toEqual([[5, 4, 3], false])
  expect(idsOf(renewed(part([4, 3, 2, 1], false), part([9, 8, 7, 6], true))))
    .toEqual([[9, 8, 7, 6], true])
  expect(idsOf(renewed(part([2, 1], false), part([], false)))).toEqual([[], false])
})
