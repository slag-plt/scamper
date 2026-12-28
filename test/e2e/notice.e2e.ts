// An administrator sets a notice for everyone (#920), which someone sees who has the IDE
// open, and someone who is not signed in. See `scamper.ts` for what it needs.

import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  dismiss,
  FILES_URL,
  newComputer,
  openBrowser,
  openFile,
  putFile,
  SCAMPER_URL,
  setting,
  shows,
  signIn,
  start,
  type,
} from './scamper'

/** Longer than a page takes until it asks the server again. */
const HEARTBEAT = { timeout: 40_000 }

describe.each(BROWSERS)('the notice for everyone with %s', (browserName) => {
  let browser: Browser
  let admin: Page
  let student: Page
  let visitor: Page
  // Which no other run had.
  const text = `Down on <b>Friday</b>, ${browserName} ${Date.now().toString()}`

  /** Other tests use the same server. */
  const removeNotice = () => admin.request.delete(
    `${SCAMPER_URL}/api/v1/admin/notice`, { headers: { origin: SCAMPER_URL } })

  beforeAll(async () => {
    browser = await openBrowser(browserName)
    admin = await signIn(browser, setting('SCAMPER_ADMINISTRATOR'))
    await removeNotice()
    student = await signIn(browser, setting('SCAMPER_PARTNER'))
    visitor = await (await newComputer(browser)).newPage()
  })
  afterAll(async () => {
    await removeNotice()
    await student.request.delete(`${FILES_URL}/noticed.scm`)
    await browser.close()
  })

  const bar = (page: Page) => page.locator('.bar', { hasText: text })

  test('comes to pages that are open, and not in the way of who types', async () => {
    await putFile(student, 'noticed.scm', '; one')
    await start(student)
    await dismiss(student)
    await openFile(student, 'noticed.scm')
    await shows(student, '; one')
    await visitor.goto(`${SCAMPER_URL}/docs.html`)

    await admin.goto(`${SCAMPER_URL}/admin`)
    await admin.getByText('There is none now.').waitFor()
    await admin.getByLabel('What it says').fill(text)
    await admin.keyboard.press('Enter')
    await admin.getByText('The notice is set.').waitFor()

    await type(student, 1, ' two')
    await bar(student).waitFor(HEARTBEAT)
    await student.keyboard.type(' three')
    await shows(student, '; one two three')
    await bar(visitor).waitFor(HEARTBEAT)
  })

  test('stays hidden for whoever hides it', async () => {
    await bar(student).getByRole('button', { name: 'Hide this notice' }).press('Enter')
    await bar(student).waitFor({ state: 'detached' })
    const answer = student.waitForResponse(/\/api\/v1\/health$/)
    await start(student)
    await (await answer).finished()
    await student.goto(`${SCAMPER_URL}/projects.html`)
    await student.getByRole('table').waitFor()
    await student.waitForTimeout(1000)
    expect(await student.getByText(text).count()).toBe(0)
  })

  test('goes once the administrator removes it, which the log has', async () => {
    await admin.getByRole('button', { name: 'Remove Notice' }).click()
    await admin.getByText('There is none now.').waitFor()
    // Has the page ask at once, as when the network is back.
    await visitor.evaluate(() => window.dispatchEvent(new Event('online')))
    await bar(visitor).waitFor({ state: 'detached' })
    await admin.getByRole('link', { name: 'Log' }).click()
    await admin.getByText(`removed the notice ${text}`).waitFor()
  })
})
