// An administrator adds an account, and someone signs in with it and types while its
// password is reset, its files are looked at, its address changes, and it is deleted (#920).
//
// See `scamper.ts` for what it needs.

import { buffer } from 'node:stream/consumers'
import JSZip from 'jszip'
import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  dismiss,
  isSaved,
  newComputer,
  openBrowser,
  openFile,
  SCAMPER_URL,
  setting,
  shows,
  signIn,
  signInByHand,
  start,
  type,
} from './scamper'

const ACCOUNTS_URL = `${SCAMPER_URL}/api/v1/admin/accounts`

/** Less than the server takes to look at every session by itself. */
const AT_ONCE_MS = 10_000

// Each goes on from where the last one ended.
describe.each(BROWSERS)('an administrator with %s', (name) => {
  let browser: Browser
  let admin: Page
  let person: Page
  const email = `new-${name}@example.edu`
  const nextEmail = `next-${name}@example.edu`
  let password: string

  /** Deletes the account, if it is there. */
  async function removeAccount() {
    const { accounts } = (await (await admin.request.get(ACCOUNTS_URL)).json()) as
      { accounts: { id: string; email: string }[] }
    for (const { id } of accounts.filter((each) => [email, nextEmail].includes(each.email))) {
      const { request } = admin
      await request.delete(`${ACCOUNTS_URL}/${id}`, { headers: { origin: SCAMPER_URL } })
    }
  }

  beforeAll(async () => {
    browser = await openBrowser(name)
    admin = await signIn(browser, setting('SCAMPER_ADMINISTRATOR'))
    await removeAccount()
    person = await (await newComputer(browser)).newPage()
  })

  afterAll(async () => {
    await removeAccount()
    await browser.close()
  })

  /** Presses Esc more often than Chromium lets a page prevent, which then opens it again. */
  async function escape() {
    for (let i = 0; i < 8; i++) await admin.keyboard.press('Escape')
  }

  /** @returns the password that the page shows for them, which is in the file too */
  async function takePassword(): Promise<string> {
    const dialog = admin.getByRole('dialog', { name: /^(Adding accounts|Resetting passwords)$/ })
    const shown = await dialog.locator('code').innerText()
    const downloading = admin.waitForEvent('download')
    await dialog.getByRole('button', { name: 'Download CSV' }).click()
    const file = await buffer(await (await downloading).createReadStream())
    expect(file.toString())
      .toBe(`\uFEFFName,Address,Password\r\n"Marsh, Cleo",${email},${shown}`)
    await dialog.getByRole('button', { name: 'Done' }).click()
    await dialog.waitFor({ state: 'hidden' })
    return shown
  }

  test('adds someone, who signs in and saves a file', async () => {
    await admin.goto(`${SCAMPER_URL}/admin?page=accounts`)
    await admin.getByRole('button', { name: 'Add Accounts…' }).click()
    // The text box has the focus.
    await admin.keyboard.type(`${setting('SCAMPER_EMAIL')}, Someone\n${email}, Marsh, Cleo`)
    await escape()
    const add = admin.getByRole('button', { name: 'Add 2 Accounts' })
    await add.press('Enter')
    await admin.getByText('There is already an account for').waitFor()
    expect(await add.evaluate((button) => button === document.activeElement)).toBe(true)
    await admin.getByRole('button', { name: 'Remove This Line' }).click()
    await admin.getByRole('button', { name: 'Add 1 Account' }).click()
    await admin.getByText('Added 1 account.').waitFor()

    // Neither leaves the passwords behind.
    await escape()
    await admin.mouse.click(5, 5)
    password = await takePassword()

    // Not to the IDE, which has WebKit fail here before one can sign in: see `signIn`.
    await person.goto(`${SCAMPER_URL}/labs.html`)
    await signInByHand(person, email, password)
    await person.getByRole('button', { name: 'Sign out' }).waitFor()
    const saved = await person.request.put(`${SCAMPER_URL}/api/v1/fs/files/lab.scm`, {
      headers: { 'Content-Type': 'application/octet-stream', 'Scamper-Client': 'e2e' },
      data: '; one',
    })
    expect(saved.status()).toBe(204)
    await start(person)
    await dismiss(person)
    await openFile(person, 'lab.scm')
    await shows(person, '; one')
    await type(person, 1, ' two')
    await isSaved(person)
  })

  test('resets their password, which signs them out at once', async () => {
    await admin.getByRole('searchbox').fill(email)
    await admin.getByRole('link', { name: 'Marsh, Cleo' }).click()
    await admin.getByText('In 1 browser').waitFor()
    const reset = admin.getByRole('button', { name: 'Reset Password…' })
    // Twice is not enough, since that is easily done without reading what it does.
    await reset.press('Enter')
    await admin.getByRole('dialog', { name: 'Reset the password of Marsh, Cleo?' }).waitFor()
    await admin.keyboard.press('Enter')
    await admin.getByRole('dialog').waitFor({ state: 'hidden' })
    await reset.click()
    await admin.getByRole('button', { name: 'Reset Password', exact: true }).click()
    await person.getByText('Your session ended').waitFor({ timeout: AT_ONCE_MS })
    const old = password
    password = await takePassword()
    await admin.getByText('Nowhere').waitFor()

    await signInByHand(person, email, old)
    await person.getByText(/invalid|wrong|incorrect/i).waitFor()
    await signInByHand(person, email, password)
    await person.getByRole('button', { name: 'Sign out' }).waitFor()
    await openFile(person, 'lab.scm')
    await shows(person, '; one two')

    // As it was before.
    await admin.goBack()
    await admin.getByRole('link', { name: 'Marsh, Cleo' }).waitFor()
    expect(await admin.getByRole('searchbox').inputValue()).toBe(email)
    expect(await admin.getByRole('row').count()).toBe(2)
  })

  test('looks at their files, and takes them along', async () => {
    await admin.getByRole('link', { name: 'Marsh, Cleo' }).click()
    await admin.getByRole('link', { name: 'Scratch' }).click()
    const text = admin.getByRole('textbox', { name: 'lab.scm, only to look at' })
    await text.getByText('; one two').waitFor()
    // Nobody who only looks changes anything.
    await text.press('End')
    await admin.keyboard.type(' three')
    expect(await text.innerText()).toContain('; one two')
    expect(await text.innerText()).not.toContain('three')
    await admin.setViewportSize({ width: 320, height: 640 })
    expect(await admin.evaluate(() => document.documentElement.scrollWidth)).toBe(320)
    await admin.setViewportSize({ width: 1280, height: 720 })

    // Whoever goes to the address of a file does not get a page of this site.
    const { searchParams } = new URL(admin.url())
    const file = await admin.request.get(`${ACCOUNTS_URL}/${searchParams.get('account')}` +
      `/projects/${searchParams.get('project')}/fs/files/lab.scm`)
    expect(await file.text()).toBe('; one two')
    expect(file.headers()).toMatchObject(
      { 'content-type': 'application/octet-stream', 'content-disposition': 'attachment' })

    await admin.getByRole('link', { name: 'Marsh, Cleo' }).click()
    const downloading = admin.waitForEvent('download')
    await admin.getByRole('button', { name: 'Download All as Zip' }).click()
    const download = await downloading
    // Some builds of WebKit have a _ for the space.
    expect(download.suggestedFilename()).toMatch(/^scamper-Marsh,[ _]Cleo-.*\.zip$/)
    const { files } = await JSZip.loadAsync(await buffer(await download.createReadStream()))
    expect(await files['Scratch/lab.scm'].async('string')).toBe('; one two')
  })

  test('changes the address that they sign in with, and nothing else', async () => {
    await admin.getByRole('button', { name: 'Change Address…' }).click()
    // The text box has the focus, with the present one in it.
    await admin.keyboard.press('ControlOrMeta+A')
    await admin.keyboard.type(nextEmail)
    await admin.keyboard.press('Enter')
    await admin.getByText(`Marsh, Cleo signs in as ${nextEmail} now.`).waitFor()
    await type(person, 1, ' three')
    await isSaved(person)

    const other = await (await newComputer(browser)).newPage()
    await other.goto(`${SCAMPER_URL}/labs.html`)
    await signInByHand(other, email, password)
    await other.getByText(/invalid|wrong|incorrect/i).waitFor()
    await signInByHand(other, nextEmail, password)
    await other.getByRole('button', { name: 'Sign out' }).waitFor()
    await other.context().close()
  })

  test('deletes their account while they type', async () => {
    await admin.getByRole('button', { name: 'Delete…' }).click()
    await admin.getByText('This also deletes 1 project with 1 file').waitFor()
    // The text box has the focus.
    await admin.keyboard.type(nextEmail)
    await admin.keyboard.press('Enter')
    await admin.getByRole('heading', { name: 'Accounts' }).waitFor()
    await admin.getByRole('table').waitFor()
    expect(await admin.getByText(nextEmail).count()).toBe(0)
    await person.getByText('Your session ended').waitFor({ timeout: AT_ONCE_MS })
    await signInByHand(person, nextEmail, password)
    await person.getByText(/invalid|wrong|incorrect/i).waitFor()
  })
})
