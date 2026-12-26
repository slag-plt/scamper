// What the tests in real browsers do with Scamper's page. They need the compose stack,
// and an account in it: SCAMPER_URL, SCAMPER_EMAIL and SCAMPER_PASSWORD.

import { chromium, firefox, webkit, type Browser, type Page } from 'playwright'
import { expect } from 'vitest'

const setting = (name: string): string => {
  const value = process.env[name]
  if (value === undefined) throw new Error(`Set ${name} (see the top of scamper.ts)`)
  return value
}

export const SCAMPER_URL = setting('SCAMPER_URL')
export const FILES_URL = `${SCAMPER_URL}/api/v1/fs/files`

/** The names of those to run in, for a machine that does not have them all. */
export const BROWSERS =
  (process.env.SCAMPER_BROWSERS ?? 'chromium firefox webkit').split(' ')

export async function openBrowser(name: string): Promise<Browser> {
  const type = [chromium, firefox, webkit].find((each) => each.name() === name)
  if (type === undefined) throw new Error(`No such browser: ${name}`)
  const server = process.env.SCAMPER_BROWSER_SERVER
  return server === undefined ? type.launch() : type.connect(server)
}

/** @returns a page at a computer of its own, where the account is signed in */
export async function signIn(browser: Browser): Promise<Page> {
  const context = await browser.newContext()
  // Not on the page, which first needs files of its own in the browser. WebKit has
  // none in a context like this one, as in Safari's private windows.
  const signedIn = await context.request.post(`${SCAMPER_URL}/api/auth/sign-in/email`, {
    headers: { origin: SCAMPER_URL },
    data: { email: setting('SCAMPER_EMAIL'), password: setting('SCAMPER_PASSWORD') },
  })
  expect(signedIn.status()).toBe(200)
  return context.newPage()
}

/** Signs in with the dialog that `page` shows. */
export async function signInByHand(page: Page): Promise<void> {
  const dialog = page.getByRole('dialog', { name: 'Sign in to Scamper' })
  await dialog.getByLabel('Email').fill(setting('SCAMPER_EMAIL'))
  await dialog.getByLabel('Password').fill(setting('SCAMPER_PASSWORD'))
  await dialog.getByRole('button', { name: 'Sign in' }).click()
}

/** Opens Scamper on `page`, and waits until it has the files. */
export async function start(page: Page, query = ''): Promise<void> {
  await page.goto(`${SCAMPER_URL}/${query}`)
  await page.getByRole('button', { name: 'Sign out' }).waitFor()
  await page.locator('.loading').waitFor({ state: 'hidden' })
}

/** Closes whatever dialog is up. */
export async function dismiss(page: Page): Promise<void> {
  if (await page.locator('dialog[open]').count() > 0) await page.keyboard.press('Escape')
}

/** @returns the text that `page` shows in the editor */
export const textOf = (page: Page) =>
  page.locator('.cm-content').first().evaluate((content) =>
    [...content.querySelectorAll('.cm-line')].map((line) => line.textContent).join('\n'))

export const saveState = (page: Page) => page.locator('.save-state').innerText()

/** Types at the end of the `line`th line, from 1. */
export async function type(page: Page, line: number, text: string): Promise<void> {
  await page.locator('.cm-line').nth(line - 1).click()
  await page.keyboard.press('End')
  await page.keyboard.type(text, { delay: 20 })
}

/** Replaces the file `name` of whoever is signed in on `page`. */
export async function putFile(page: Page, name: string, data: string): Promise<void> {
  const url = `${FILES_URL}/${encodeURIComponent(name)}`
  await page.request.delete(url)
  const headers = { 'Content-Type': 'application/octet-stream', 'Scamper-Client': 'e2e' }
  const saved = await page.request.put(url, { headers, data })
  expect(saved.status()).toBe(204)
}

/** @returns what the file `name` has in it, or null if there is none */
export async function storedIn(page: Page, name: string): Promise<string | null> {
  const response = await page.request.get(`${FILES_URL}/${encodeURIComponent(name)}`)
  return response.ok() ? response.text() : null
}
