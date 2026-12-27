// An administrator sees how the server is doing, and downloads a copy of its database
// (#920). That server-restore takes one is tested by CI's `server-smoke` job. See
// `scamper.ts` for what it needs.

import { buffer } from 'node:stream/consumers'
import { gunzipSync } from 'node:zlib'

import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  nameOf,
  openBrowser,
  openFile,
  putFile,
  SCAMPER_URL,
  setting,
  shows,
  signIn,
  start,
} from './scamper'

describe.each(BROWSERS)('the database with %s', (browserName) => {
  let browser: Browser
  let admin: Page
  let student: Page

  beforeAll(async () => {
    browser = await openBrowser(browserName)
    admin = await signIn(browser, setting('SCAMPER_ADMINISTRATOR'))
    // Not the first account, which CI has administer the server too.
    student = await signIn(browser, setting('SCAMPER_PARTNER'))
  })
  afterAll(async () => { await browser.close() })

  test('is on the overview, with how many people have a file open', async () => {
    await admin.goto(`${SCAMPER_URL}/admin`)
    await admin.getByText('Size of the database').waitFor()
    const people = async () => {
      await admin.evaluate(() => window.dispatchEvent(new Event('focus')))
      const fact = await admin.locator('dt', { hasText: 'With a file open now' })
        .locator('+ dd').innerText()
      return parseInt(fact) || 0
    }
    // Nobody, unless the page of another test is not quite gone.
    await expect.poll(people, { timeout: 30_000 }).toBe(0)
    await putFile(student, 'copied.scm', `; of ${browserName}`)
    await start(student)
    await openFile(student, 'copied.scm')
    await shows(student, `; of ${browserName}`)
    await expect.poll(people, { timeout: 30_000 }).toBe(1)
  })

  test('is downloaded with the password, and all of it', async () => {
    await admin.getByRole('link', { name: 'Database', exact: true }).first().press('Enter')
    await admin.getByRole('button', { name: 'Download Copy…' }).press('Enter')
    await admin.getByRole('dialog', { name: 'Download a copy of the database' }).waitFor()
    const downloading = admin.waitForEvent('download')
    // The text box has the focus.
    await admin.keyboard.type(setting('SCAMPER_PASSWORD'))
    await admin.keyboard.press('Enter')
    const file = await downloading
    expect(file.suggestedFilename()).toMatch(/^scamper-\d{8}-\d{6}\.sql\.gz$/)
    await admin.getByText(`Downloaded ${file.suggestedFilename()}`).waitFor()

    const dump = gunzipSync(await buffer(await file.createReadStream())).toString()
    expect(dump).toMatch(/\n-- Dump completed.*\n$/)
    // In which files are in hexadecimal.
    expect(dump).toContain(Buffer.from(`; of ${browserName}`).toString('hex').toUpperCase())

    await admin.getByRole('link', { name: 'Log' }).click()
    await admin.getByText(`${await nameOf(admin)} took a copy of the database`).first().waitFor()
  })

  test('is not for anyone else', async () => {
    const reply = await student.request.post(`${SCAMPER_URL}/api/v1/admin/database/copy`, {
      headers: { origin: SCAMPER_URL }, data: { password: setting('SCAMPER_PASSWORD') },
    })
    expect(reply.status()).toBe(403)
  })
})
