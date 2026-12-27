import { Readable } from 'node:stream'
import { gunzipSync, gzipSync } from 'node:zlib'

import {
  findByLabelText,
  findByRole,
  fireEvent,
  getAllByRole,
  getByRole,
  queryByRole,
} from '@testing-library/dom'
import { flushPromises, mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { memoryStores } from '../../../server/src/store'
import type { Stores } from '../../../server/src/stores'
import AdminApp from '../../../src/app/admin/AdminApp.vue'
import * as Connectivity from '../../../src/app/web/connectivity'
import { setAccount } from '../../../src/fs/account'
import { ServerAdmin } from '../../../src/fs/server-admin'
import { USER } from '../../stubs/file-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { PASSWORD, Site } from '../../stubs/site'
import { button, says, status } from '../page'

// The pages of administrators about the server and its database (#920), with the server's
// own routes at the other end. Whoever is signed in is Ada, and an administrator here.

const NOW = new Date('2026-12-27T14:05:09Z')

let site: Site
let stores: Stores
let unmount: (() => void) | undefined

/** Has the server have a database with a backup from `backupAt`. */
function haveDatabase(backupAt: string | null = '2026-12-27T03:00:00.000Z') {
  stores.census = () => Promise.resolve({
    accounts: 1204, files: 100_000, versions: 1_234_567,
    database: { size: 734_003_200, backupAt },
  })
}

beforeEach(() => {
  installMemoryStorage()
  site = Site.install()
  stores = site.stores
  vi.useFakeTimers({ toFake: ['Date'], now: NOW })
  const { accounts } = site.stores
  accounts.add(USER, { name: 'Ada Lovelace', email: 'ada@example.edu' })
  accounts.administrators.add(USER)
  accounts.passwords.set(USER, PASSWORD)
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

/** Opens the page at `address`, or loads again the one that is open. */
function open(address?: string) {
  unmount?.()
  if (address !== undefined) window.history.replaceState(null, '', address)
  const page = mount(AdminApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
}

describe('the overview', () => {
  /** @returns what the page says of each thing */
  async function facts(): Promise<Record<string, string>> {
    await vi.waitFor(() => { expect(document.querySelector('dl')).not.toBeNull() })
    const textsOf = (tag: string) =>
      [...document.querySelectorAll(tag)].map(({ textContent }) => textContent)
    const values = textsOf('dd')
    return Object.fromEntries(textsOf('dt').map((name, i) => [name, values[i]]))
  }

  test('is what /admin opens with, and says how the server is doing', async () => {
    haveDatabase()
    stores.peopleHere = () => 3
    open('/admin')
    const { Version, 'Running since': since, 'Last backup': backup, ...others } = await facts()
    expect(Version).toMatch(/^\d+\.\d+\.\d+/)
    expect(since).toContain(new Date(performance.timeOrigin).toLocaleString())
    expect(backup).toBe(`${new Date('2026-12-27T03:00Z').toLocaleString()} (11 hours ago)`)
    expect(others).toEqual({
      'With a file open now': '3 people', Accounts: '1,204', Files: '100,000',
      'Saved versions': '1,234,567', 'Size of the database': '700 MB',
    })
    expect(document.querySelector('.warning')).toBeNull()
    expect(document.title).toBe('Overview · Scamper')
    expect(getByRole(document.body, 'link', { name: 'Overview' }).getAttribute('aria-current'))
      .toBe('page')
    await says('A copy that someone downloads from Database does not count')
  })

  test.each([
    ['2026-12-25T14:05:10.000Z', null],
    ['2026-12-25T14:05:08.000Z', 'The last backup is from 2 days ago.'],
    // Less than three times 24 hours, but Thursday is three days before Sunday.
    ['2026-12-24T15:00:00.000Z', 'The last backup is from 3 days ago.'],
    ['2026-11-01T14:00:00.000Z', 'The last backup is from November 1, 2026.'],
    [null, 'The log has no backup of the database.'],
  ])('with a last backup from %s warns: %s', async (at, warning) => {
    haveDatabase(at)
    open('/admin?page=overview')
    await facts()
    expect(document.querySelector('.warning strong')?.textContent).toBe(warning ?? undefined)
  })

  test('without a database says so, and nothing of backups', async () => {
    open('/admin?page=nothing')
    expect(Object.keys(await facts())).toEqual(
      ['Version', 'Running since', 'With a file open now', 'Accounts', 'Files', 'Saved versions'])
    expect((await facts())['With a file open now']).toBe('Nobody')
    await says('This server has no database.')
    expect(document.querySelector('.warning')).toBeNull()
  })

  test('is hidden once the session has ended', async () => {
    haveDatabase()
    open('/admin')
    await facts()
    site.hasForgotten = true
    window.dispatchEvent(new Event('focus'))
    await says('Your session ended. Sign in to carry on.')
    expect(document.querySelector('dl')).toBeNull()
    expect(document.body.textContent).not.toMatch(/1,204|700 MB/)
  })
})

describe('the database', () => {
  /** What the browser was given to download, by its name. */
  let downloads: [string, Blob][]
  /** What the server makes, which goes on until the test ends it. */
  let copy: Readable

  const COPY = gzipSync('-- Dump completed')

  beforeEach(() => {
    haveDatabase()
    downloads = []
    const blobs: Blob[] = []
    URL.createObjectURL = vi.fn((blob: Blob) => `blob:${blobs.push(blob) - 1}`)
    URL.revokeObjectURL = vi.fn()
    vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(
      function (this: HTMLAnchorElement) {
        downloads.push([this.download, blobs[Number(this.href.replace('blob:', ''))]])
      })
    copy = new Readable({ read: () => undefined })
    stores.copies = { begin: () => Promise.resolve(copy) }
  })

  /** Opens the page, and types a password. @returns the dialog */
  async function ask(password: string) {
    open('/admin?page=database')
    await says('Download Copy…')
    button('Download Copy…').click()
    return send(password)
  }

  async function send(password: string) {
    const dialog = await findByRole(document.body, 'dialog',
      { name: 'Download a copy of the database' })
    fireEvent.input(await findByLabelText(dialog, 'Your password, once more'),
      { target: { value: password } })
    getByRole(dialog, 'button', { name: 'Download' }).click()
    await flushPromises()
    return dialog
  }

  const isGone = (dialog: HTMLElement) =>
    vi.waitFor(() => { expect(dialog.isConnected).toBe(false) })

  test('says what a copy has, and how to put it back', async () => {
    open('/admin?page=database')
    await says('every student’s files with their saved versions')
    await says('the hashes of all passwords')
    await says('scripts/server/server-restore')
    await says('it does not count as a backup')
    expect(getAllByRole(getByRole(document.body, 'main'), 'button')).toHaveLength(1)
  })

  test('is downloaded once all of it is there', async () => {
    const dialog = await ask(PASSWORD)
    copy.push(COPY.subarray(0, 10))
    await flushPromises()
    expect(getByRole(dialog, 'status').textContent).toContain('Downloading…')
    expect(getByRole<HTMLButtonElement>(dialog, 'button', { name: 'Download' }).disabled).toBe(true)
    expect(downloads).toEqual([])
    copy.push(COPY.subarray(10))
    copy.push(null)
    await isGone(dialog)
    expect(status()).toMatch(/^Downloaded scamper-20261227-140509\.sql\.gz \(\d+ B\)\.$/)
    expect(downloads.map(([name]) => name)).toEqual(['scamper-20261227-140509.sql.gz'])
    expect(gunzipSync(await downloads[0][1].arrayBuffer()).toString()).toBe('-- Dump completed')
  })

  test('is not for a wrong password, after which one can type another', async () => {
    const dialog = await ask('wrong')
    await vi.waitFor(() => {
      expect(getByRole(dialog, 'alert').textContent).toBe('That is not your password.')
    })
    expect(document.activeElement).toBe(dialog.querySelector('#own-password'))
    copy.push(COPY)
    copy.push(null)
    await send(PASSWORD)
    await isGone(dialog)
    expect(downloads).toHaveLength(1)
  })

  test.each([
    // As the server does.
    ['breaks off', () => copy.destroy(new Error('gone'))],
    // As it can look behind a proxy.
    ['ends too early', () => copy.push(null)],
  ])('is not kept if it %s', async (_, end) => {
    const dialog = await ask(PASSWORD)
    copy.push(COPY.subarray(0, 20))
    end()
    await vi.waitFor(() => {
      expect(getByRole(dialog, 'alert').textContent)
        .toBe('The copy broke off, so it is not kept. Try again.')
    })
    expect(downloads).toEqual([])
  })

  test('ends as one cancels it', async () => {
    const asked = vi.spyOn(ServerAdmin.prototype, 'copyDatabase')
    const dialog = await ask(PASSWORD)
    getByRole(dialog, 'button', { name: 'Cancel' }).click()
    await isGone(dialog)
    // As if the last of it were on the way already.
    copy.push(COPY)
    copy.push(null)
    await expect(asked.mock.results[0].value).rejects.toThrow()
    expect([status(), downloads]).toEqual(['', []])
  })

  test('ends with the session, and the page says so after signing in again', async () => {
    const dialog = await ask(PASSWORD)
    copy.push(COPY.subarray(0, 10))
    site.hasForgotten = true
    window.dispatchEvent(new Event('focus'))
    await says('Your session ended. Sign in to carry on.')
    await isGone(dialog)

    // Which loads the page again. It says so only once.
    const INTERRUPTED = 'You were interrupted. No copy of the database was downloaded.'
    site.hasForgotten = false
    open()
    await says('Download Copy…')
    expect(document.body.textContent).toContain(INTERRUPTED)
    open()
    await says('Download Copy…')
    expect(document.body.textContent).not.toContain(INTERRUPTED)
    expect(downloads).toEqual([])
  })

  test('is not there in memory', async () => {
    stores.census = memoryStores().census
    open('/admin?page=database')
    await says('This server has no database, so there is nothing to copy.')
    expect(queryByRole(document.body, 'button', { name: 'Download Copy…' })).toBeNull()
  })

  test('is out of reach for someone who is no administrator any more', async () => {
    open('/admin?page=database')
    await says('Download Copy…')
    button('Download Copy…').click()
    site.stores.accounts.administrators.clear()
    const dialog = await send(PASSWORD)
    await says('This page is only for the administrators of this server')
    await isGone(dialog)
    expect(document.body.textContent).not.toContain('700 MB')
  })
})
