import { fireEvent, getByLabelText } from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, expect, test, vi } from 'vitest'

import AdminApp from '../../../src/app/admin/AdminApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { setAccount } from '../../../src/fs/account'
import { USER } from '../../stubs/file-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { Site } from '../../stubs/site'
import { answer, button, says, status } from '../page'

// Where administrators set the notice for everyone (#920), at the end of the overview, with
// the server's own routes at the other end.

let site: Site
let unmount: () => void

const open = () => {
  const page = mount(AdminApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
}

const shows = (address: string) => {
  window.history.replaceState(null, '', address)
  open()
}

beforeEach(async () => {
  installMemoryStorage()
  site = Site.install()
  const { accounts } = site.stores
  accounts.add(USER, { name: 'Ada Lovelace', email: 'ada@example.edu' })
  accounts.administrators.add(USER)
  shows('/admin')
  await says('Notice for everyone')
})

afterEach(() => {
  unmount()
  Connectivity.stop()
  setAccount(null)
  window.history.replaceState(null, '', '/')
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

const field = (label: string) => getByLabelText<HTMLInputElement>(document.body, label)

function write(text: string, end = '') {
  fireEvent.input(field('What it says'), { target: { value: text } })
  fireEvent.input(field('Ends by itself (optional)'), { target: { value: end } })
}

const current = () => document.querySelector('.current')?.textContent.replace(/\s+/g, ' ')

test('is set, replaced and removed', async () => {
  await says('There is none now.')
  write('Down on Friday')
  button('Set Notice').click()
  await vi.waitFor(() => { expect(status()).toBe('The notice is set.') })
  const first = await site.stores.notices.current()
  expect(first).toMatchObject({ text: 'Down on Friday', endsAt: null })
  // Also in the bar on top, at once.
  await vi.waitFor(() => {
    expect(document.querySelector('[aria-live]')?.textContent).toBe('Down on Friday')
  })
  expect(current()).toContain(`Since ${new Date(first?.at ?? '').toLocaleString()}`)
  expect(current()).not.toContain('until')
  expect(field('What it says').value).toBe('')

  // By the clock of this computer.
  const end = new Date(Date.now() + 60 * 60 * 1000)
  end.setSeconds(0, 0)
  const local = new Date(end.getTime() - end.getTimezoneOffset() * 60_000)
  write('Down on Monday', local.toISOString().slice(0, 16))
  button('Replace Notice').click()
  await vi.waitFor(() => { expect(current()).toContain('Down on Monday') })
  expect((await site.stores.notices.current())?.endsAt).toBe(end.toISOString())
  expect(current()).toContain(`until ${end.toLocaleString()}`)
  expect(field('Ends by itself (optional)').value).toBe('')

  await flushPromises()
  button('Remove Notice').click()
  await says('There is none now.')
  expect(await site.stores.notices.current()).toBeUndefined()
  await vi.waitFor(() => { expect(document.activeElement).toBe(field('What it says')) })
  expect(button('Set Notice')).toBeDefined()

  unmount()
  shows('/admin?page=log')
  await says('Ada Lovelace removed the notice Down on Monday')
  await says('Ada Lovelace set the notice Down on Friday')
})

test('leaves the focus with someone who went on while it was removed', async () => {
  await site.stores.notices.set('Down on Friday', null)
  await Connectivity.checkNow()
  await vi.waitFor(() => { expect(current()).toContain('Down on Friday') })
  button('Remove Notice').click()
  field('Ends by itself (optional)').focus()
  await vi.waitFor(() => { expect(status()).toBe('The notice is removed.') })
  await flushPromises()
  expect(document.activeElement).toBe(field('Ends by itself (optional)'))
})

test('keeps what one has typed if the server does not take it', async () => {
  write('Down last Friday', '2026-01-02T17:00')
  button('Set Notice').click()
  expect(await answer('Setting the notice did not work', 'OK'))
    .toContain('A notice can only end within a year from now.')
  expect(await site.stores.notices.current()).toBeUndefined()
  expect(field('What it says').value).toBe('Down last Friday')
})

test('is set once by a double click', async () => {
  const set = vi.spyOn(site.stores.notices, 'set')
  write('Down on Friday')
  button('Set Notice').click()
  button('Set Notice').click()
  await vi.waitFor(() => { expect(status()).toBe('The notice is set.') })
  await flushPromises()
  expect(document.querySelector('dialog[open]')).toBeNull()
  expect(set).toHaveBeenCalledOnce()
  write('Down on Monday')
  button('Replace Notice').click()
  await vi.waitFor(() => { expect(current()).toContain('Down on Monday') })
})

test('keeps what one has typed while one signs in again', async () => {
  write('Down on Friday', '2027-01-01T17:00')
  site.hasForgotten = true
  button('Set Notice').click()
  await says('Your session ended.')
  expect(document.body.textContent).not.toContain('Notice for everyone')

  // They come back, which loads the page again.
  site.hasForgotten = false
  unmount()
  open()
  await says('Notice for everyone')
  expect(field('What it says').value).toBe('Down on Friday')
  expect(field('Ends by itself (optional)').value).toBe('2027-01-01T17:00')
  // It is not there for good.
  expect((window.history.state as { notice?: object }).notice).toBeUndefined()
})

test('is out of reach for someone who is no administrator any more', async () => {
  write('Down on Friday')
  site.stores.accounts.administrators.clear()
  button('Set Notice').click()
  await says('This page is only for the administrators of this server')
  expect(await site.stores.notices.current()).toBeUndefined()
})
