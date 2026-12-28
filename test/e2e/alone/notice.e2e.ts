// An administrator sets a notice for everyone (#920), which someone sees who has the IDE
// open, and someone who is not signed in. There is one at a time, for the whole server.

import type { Page } from 'playwright'
import { afterAll, beforeAll, expect, test } from 'vitest'

import { BROWSER, newComputer, shows, signIn, start, startWith, type } from '../scamper'
import { ADMIN_URL, ADMINISTRATOR, ask, putFile, SCAMPER_URL, student } from '../server'

// Which no other run had.
const TEXT = `Down on <b>Friday</b>, ${BROWSER} ${Date.now()}`

let administrator: Page
let someone: Page
let visitor: Page

const removeNotice = () => ask(administrator, 'DELETE', `${ADMIN_URL}/notice`)

beforeAll(async () => {
  administrator = await signIn(ADMINISTRATOR)
  await removeNotice()
  someone = await signIn(student(1))
  visitor = await (await newComputer()).newPage()
})
afterAll(removeNotice)

const bar = (page: Page) => page.locator('.bar', { hasText: TEXT })

/** Has a page ask the server at once, as when the network is back. */
const askAgain = (page: Page) => page.evaluate(() => window.dispatchEvent(new Event('online')))

/** Waits for the notice. That pages ask for it by themselves is tried in one browser. */
async function comesTo(page: Page) {
  if (BROWSER !== 'chromium') await askAgain(page)
  // Longer than a page takes until it asks again.
  await bar(page).waitFor({ timeout: 40_000 })
}

test('comes to pages that are open, and not in the way of who types', async () => {
  await putFile(someone, 'noticed.scm', '; one')
  await startWith(someone, 'noticed.scm', '; one')
  await visitor.goto(`${SCAMPER_URL}/docs.html`)

  await administrator.goto(`${SCAMPER_URL}/admin`)
  await administrator.getByText('There is none now.').waitFor()
  await administrator.getByLabel('What it says').fill(TEXT)
  await administrator.keyboard.press('Enter')
  await administrator.getByText('The notice is set.').waitFor()

  await type(someone, 1, ' two')
  await comesTo(someone)
  await someone.keyboard.type(' three')
  await shows(someone, '; one two three')
  await comesTo(visitor)
})

test('stays hidden for whoever hides it', async () => {
  await bar(someone).getByRole('button', { name: 'Hide this notice' }).press('Enter')
  await bar(someone).waitFor({ state: 'detached' })
  const answer = someone.waitForResponse(/\/api\/v1\/health$/)
  await start(someone)
  await (await answer).finished()
  await someone.goto(`${SCAMPER_URL}/projects.html`)
  await someone.getByRole('table').waitFor()
  await someone.waitForTimeout(1000)
  expect(await someone.getByText(TEXT).count()).toBe(0)
})

test('goes once the administrator removes it, which the log has', async () => {
  await administrator.getByRole('button', { name: 'Remove Notice' }).click()
  await administrator.getByText('There is none now.').waitFor()
  await askAgain(visitor)
  await bar(visitor).waitFor({ state: 'detached' })
  await administrator.getByRole('link', { name: 'Log' }).click()
  await administrator.getByText(`removed the notice ${TEXT}`).waitFor()
})
