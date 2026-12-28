// An administrator sees how the server is doing, and downloads a copy of its database
// (#920). `scripts.e2e.ts` restores one.

import { buffer } from 'node:stream/consumers'
import { gunzipSync } from 'node:zlib'
import type { Page } from 'playwright'
import { beforeAll, expect, test } from 'vitest'

import { BROWSER, comeBackTo, signIn, startWith } from '../scamper'
import { ADMINISTRATOR, putFile, SCAMPER_URL, student } from '../server'

const TEXT = `; of ${BROWSER}`

let administrator: Page

beforeAll(async () => { administrator = await signIn(ADMINISTRATOR) })

test('is on the overview, with how many people have a file open', async () => {
  await administrator.goto(`${SCAMPER_URL}/admin`)
  await administrator.getByText('Size of the database').waitFor()
  const people = async () => {
    await comeBackTo(administrator)
    const fact = await administrator.locator('dt', { hasText: 'With a file open now' })
      .locator('+ dd').innerText()
    return parseInt(fact) || 0
  }
  // Nobody, unless the page of another test is not quite gone.
  await expect.poll(people, { timeout: 30_000 }).toBe(0)
  const someone = await signIn(student(1))
  await putFile(someone, 'copied.scm', TEXT)
  await startWith(someone, 'copied.scm', TEXT)
  await expect.poll(people, { timeout: 30_000 }).toBe(1)
})

test('is downloaded with the password, and all of it', async () => {
  await administrator.getByRole('link', { name: 'Database', exact: true }).first().press('Enter')
  await administrator.getByRole('button', { name: 'Download Copy…' }).press('Enter')
  await administrator.getByRole('dialog', { name: 'Download a copy of the database' }).waitFor()
  const downloading = administrator.waitForEvent('download')
  // The text box has the focus.
  await administrator.keyboard.type(ADMINISTRATOR)
  await administrator.keyboard.press('Enter')
  const file = await downloading
  expect(file.suggestedFilename()).toMatch(/^scamper-\d{8}-\d{6}\.sql\.gz$/)
  await administrator.getByText(`Downloaded ${file.suggestedFilename()}`).waitFor()

  const dump = gunzipSync(await buffer(await file.createReadStream())).toString()
  expect(dump).toMatch(/\n-- Dump completed.*\n$/)
  // In which files are in hexadecimal.
  expect(dump).toContain(Buffer.from(TEXT).toString('hex').toUpperCase())

  await administrator.getByRole('link', { name: 'Log' }).click()
  await administrator.getByText(`${ADMINISTRATOR} took a copy of the database`).first().waitFor()
})
