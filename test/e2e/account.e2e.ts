// Someone changes their name and their password at the end of the Projects page (#920),
// while a file is open in another tab and on another computer.
//
// See `scamper.ts` for what it needs.

import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  dismiss,
  isSaved,
  nameOf,
  openBrowser,
  openFile,
  PROJECTS_URL,
  putFile,
  SCAMPER_URL,
  setting,
  shows,
  signIn,
  signInByHand,
  start,
  storedIn,
  type,
} from './scamper'

// Not SCAMPER_EMAIL, whose session CI goes on with: a new password ends it.
const WHO = setting('SCAMPER_PARTNER')
const OLD = setting('SCAMPER_PASSWORD')
const NEW = 'another password'
const NEW_NAME = 'Someone Else'

describe.each(BROWSERS)('one\'s own account with %s', (browserName) => {
  let browser: Browser
  let here: Page
  let tab: Page
  let there: Page
  let oldName: string

  beforeAll(async () => {
    browser = await openBrowser(browserName)
    here = await signIn(browser, WHO)
    tab = await here.context().newPage()
    there = await signIn(browser, WHO)
    oldName = await nameOf(here)
    await putFile(here, 'lab.scm', '; one\n; two\n; three')
  })

  /** Asks for a change of the account, as a page does. */
  const change = (what: string, data: object) =>
    here.request.post(`${SCAMPER_URL}/api/auth/${what}`, { headers: { origin: SCAMPER_URL }, data })

  afterAll(async () => {
    // For the other tests. The first is refused if the password is still the old one.
    await change('change-password', { currentPassword: NEW, newPassword: OLD })
    await change('update-user', { name: oldName })
    await browser.close()
  })

  /** Goes from the IDE to the account. */
  async function goToAccount(page: Page) {
    await page.getByRole('menuitem', { name: 'File' }).click()
    await page.getByRole('menuitem', { name: 'Your Account…' }).click()
    await page.waitForURL('**/projects.html#account')
    await page.getByRole('region', { name: 'Your account' }).waitFor()
  }

  test('the File menu leads to it, past the projects, once the open file is saved', async () => {
    // Too low for the list and the account.
    await here.setViewportSize({ width: 1000, height: 300 })
    await start(here)
    await dismiss(here)
    await openFile(here, 'lab.scm')
    await shows(here, '; one\n; two\n; three')
    await type(here, 1, '!')
    await goToAccount(here)
    expect(await storedIn(here, 'lab.scm')).toBe('; one!\n; two\n; three')

    const isInView = () => here.getByRole('heading', { name: 'Your account' })
      .evaluate((heading) => {
        const { top, bottom } = heading.getBoundingClientRect()
        return window.scrollY > 0 && top >= 0 && bottom <= window.innerHeight
      })
    await expect.poll(isInView).toBe(true)
    await here.keyboard.press('Tab')
    await here.keyboard.press('Enter')
    await here.getByRole('dialog', { name: 'Change your name' }).waitFor()
    await here.keyboard.press('Escape')

    // The browser itself does this if the page is there already.
    await here.evaluate(() => { window.scrollTo(0, 0) })
    await here.getByRole('link', { name: oldName }).click()
    await expect.poll(isInView).toBe(true)
  })

  test('a new name is on every page that is opened then, also those of others', async () => {
    const ask = async (page: Page, method: string, url: string, data?: object) =>
      (await page.request.fetch(url, { method, data })).json() as Promise<unknown>
    const { id } = await ask(here, 'POST', PROJECTS_URL, { name: 'Lab 3' }) as { id: string }
    const project = `${PROJECTS_URL}/${id}`
    const { links } = await ask(here, 'PUT', `${project}/sharing/links/edit`) as
      { links: { edit: string } }
    const partner = await signIn(browser)
    await ask(partner, 'POST', `${PROJECTS_URL}/join`, { link: links.edit })
    const headers = { 'Content-Type': 'application/octet-stream', 'Scamper-Client': 'e2e' }
    await here.request.put(`${project}/fs/files/lab.scm`, { headers, data: '; one' })

    try {
      await here.goto(`${SCAMPER_URL}/projects.html#account`)
      await here.getByRole('button', { name: 'Change name…' }).click()
      await here.getByRole('dialog').getByRole('textbox').fill(` ${NEW_NAME} `)
      await here.keyboard.press('Enter')
      await here.getByRole('link', { name: NEW_NAME }).waitFor()

      for (const page of [tab, partner]) {
        await start(page, `?project=${id}`)
        await dismiss(page)
        await openFile(page, 'lab.scm')
        await shows(page, '; one')
      }
      await partner.getByText(`from ${NEW_NAME}`).waitFor()
      await partner.getByRole('list', { name: 'Also in this file' }).getByText(NEW_NAME).waitFor()
      await partner.goto(`${SCAMPER_URL}/projects.html`)
      await partner.getByRole('cell', { name: `from ${NEW_NAME}` }).waitFor()
    } finally {
      await here.request.delete(`${project}/sharing`)
      await here.request.delete(project)
      await partner.context().close()
    }
  })

  test('a new password ends the session of the other computer only, and no edits are lost', async () => {
    await putFile(here, 'lab.scm', '; one\n; two\n; three')
    for (const page of [tab, there]) {
      await start(page)
      await dismiss(page)
      await openFile(page, 'lab.scm')
      await shows(page, '; one\n; two\n; three')
    }
    await type(there, 3, ' there')

    await here.goto(`${SCAMPER_URL}/projects.html#account`)
    await here.getByRole('button', { name: 'Change password…' }).click()
    const dialog = here.getByRole('dialog', { name: 'Change your password' })
    // The first field has the focus.
    await here.keyboard.type(OLD)
    await dialog.getByLabel('New password (at least 8 characters)').fill(NEW)
    await dialog.getByLabel('New password again').fill(NEW)
    await here.keyboard.press('Enter')
    await here.getByRole('dialog', { name: 'Your password is changed' }).waitFor()
    await dismiss(here)

    // By then the server has looked at the sessions of all of them.
    await there.getByText('Your session ended').waitFor({ timeout: 60_000 })
    await type(tab, 2, ' in the tab')
    const expected = '; one\n; two in the tab\n; three there'
    await shows(tab, expected)
    await isSaved(tab)
    expect(await tab.locator('dialog[open]').count()).toBe(0)
    expect(await storedIn(here, 'lab.scm')).toBe(expected)

    await signInByHand(there, WHO, NEW)
    await there.getByRole('button', { name: 'Sign out' }).waitFor()
    await openFile(there, 'lab.scm')
    await shows(there, expected)
  })
})
