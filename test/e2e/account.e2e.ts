// Someone changes their name and their password at the end of the Projects page (#920),
// while a file is open in another tab and on another computer.

import type { Page } from 'playwright'
import { afterAll, beforeAll, expect, test } from 'vitest'

import {
  BROWSER, dismiss, isSaved, openFile, shows, signIn, signInByHand, startWith, type,
} from './scamper'
import {
  addressOf, ADMINISTRATOR, makeAccount, makeProject, personWithoutPage, putFile,
  removeAccounts, SCAMPER_URL, scratchOf, shareWith, storedIn, student, type Person,
} from './server'

// Not a student, whose password the next test has to know.
const WHO = `own-${BROWSER}`
const OLD_NAME = 'Marsh, Cleo'
const NEW_NAME = 'Someone Else'
const NEW = 'another password'
const TEXT = '; one\n; two\n; three'

let administrator: Person
let old: string
let here: Page
let tab: Page
let there: Page

beforeAll(async () => {
  administrator = await personWithoutPage(ADMINISTRATOR)
  old = await makeAccount(administrator, { name: OLD_NAME, email: addressOf(WHO) })
  here = await signIn(WHO, old)
  tab = await here.context().newPage()
  there = await signIn(WHO, old)
  await putFile(here, 'lab.scm', TEXT)
})

afterAll(() => removeAccounts(administrator, addressOf(WHO)))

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
  await startWith(here, 'lab.scm', TEXT)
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
  await here.getByRole('link', { name: OLD_NAME }).click()
  await expect.poll(isInView).toBe(true)
})

test('a new name is on every page that is opened then, also those of others', async () => {
  const partner = await signIn(student(1))
  const project = await makeProject(here, 'Lab 3', { 'lab.scm': '; one' })
  await shareWith(partner, here, project)

  await here.goto(`${SCAMPER_URL}/projects.html#account`)
  await here.getByRole('button', { name: 'Change name…' }).click()
  await here.getByRole('dialog').getByRole('textbox').fill(` ${NEW_NAME} `)
  await here.keyboard.press('Enter')
  await here.getByRole('link', { name: NEW_NAME }).waitFor()

  for (const page of [tab, partner]) {
    await startWith(page, 'lab.scm', '; one', `?project=${project}`)
  }
  await partner.getByText(`from ${NEW_NAME}`).waitFor()
  await partner.getByRole('list', { name: 'Also in this file' }).getByText(NEW_NAME).waitFor()
  await partner.goto(`${SCAMPER_URL}/projects.html`)
  await partner.getByRole('cell', { name: `from ${NEW_NAME}` }).waitFor()
  await partner.context().close()
})

test('a new password ends the session of the other computer only, and no edits are lost', async () => {
  await putFile(here, 'lab.scm', TEXT)
  // The tab was in the project of the last test.
  const scratch = `?project=${await scratchOf(here)}`
  for (const page of [tab, there]) await startWith(page, 'lab.scm', TEXT, scratch)
  await type(there, 3, ' there')

  await here.goto(`${SCAMPER_URL}/projects.html#account`)
  await here.getByRole('button', { name: 'Change password…' }).click()
  const dialog = here.getByRole('dialog', { name: 'Change your password' })
  // The first field has the focus.
  await here.keyboard.type(old)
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
