// Someone changes their password while a file is open in two tabs and on another computer
// (#920).
//
// See `scamper.ts` for what it needs.

import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  dismiss,
  isSaved,
  openBrowser,
  openFile,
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

const OLD = setting('SCAMPER_PASSWORD')
const NEW = 'another password'

describe.each(BROWSERS)('a new password with %s', (name) => {
  let browser: Browser
  let here: Page
  let tab: Page
  let there: Page

  beforeAll(async () => {
    browser = await openBrowser(name)
    here = await signIn(browser)
    tab = await here.context().newPage()
    there = await signIn(browser)
    await putFile(here, 'lab.scm', '; one\n; two\n; three')
  })

  afterAll(async () => {
    // For the other tests. It is refused if the password is still the old one.
    await here.request.post(`${SCAMPER_URL}/api/auth/change-password`, {
      headers: { origin: SCAMPER_URL },
      data: { currentPassword: NEW, newPassword: OLD },
    })
    await browser.close()
  })

  test('ends the session of the other computer only, and nothing typed is lost', async () => {
    for (const page of [here, tab, there]) {
      await start(page)
      await dismiss(page)
      await openFile(page, 'lab.scm')
      await shows(page, '; one\n; two\n; three')
    }
    await type(there, 3, ' there')

    await here.getByRole('menuitem', { name: 'File' }).click()
    await here.getByRole('menuitem', { name: 'Change Password…' }).click()
    const dialog = here.getByRole('dialog', { name: 'Change your password' })
    // The first field has the focus.
    await here.keyboard.type(OLD)
    await dialog.getByLabel('New password (at least 8 characters)').fill(NEW)
    await dialog.getByLabel('New password again').fill(NEW)
    await here.keyboard.press('Enter')
    await here.getByRole('dialog', { name: 'Your password is changed' }).waitFor()
    await dismiss(here)

    // By then the server has looked at the sessions of all three.
    await there.getByText('Your session ended').waitFor({ timeout: 60_000 })
    await Promise.all([type(here, 1, ' here'), type(tab, 2, ' in the tab')])
    const expected = '; one here\n; two in the tab\n; three there'
    for (const page of [here, tab]) {
      await shows(page, expected)
      await isSaved(page)
      expect(await page.locator('dialog[open]').count()).toBe(0)
    }
    expect(await storedIn(here, 'lab.scm')).toBe(expected)

    await signInByHand(there, undefined, NEW)
    await there.getByRole('button', { name: 'Sign out' }).waitFor()
    await openFile(there, 'lab.scm')
    await shows(there, expected)
  })
})
