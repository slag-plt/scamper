// What the tests in real browsers do with Scamper's pages. They need the server that
// scripts/server/test-server starts, and accounts in it: SCAMPER_URL, SCAMPER_EMAIL and
// SCAMPER_PASSWORD. For sharing they need
// SCAMPER_PARTNER, the address of someone else with the same password, and for labs
// SCAMPER_INSTRUCTOR, that of someone who may run them. SCAMPER_ADMINISTRATOR is that of
// someone who administers the server.

import {
  chromium,
  firefox,
  webkit,
  type Browser,
  type BrowserContext,
  type Locator,
  type Page,
  type Request,
} from 'playwright'
import { expect } from 'vitest'

export const setting = (name: string): string => {
  const value = process.env[name]
  if (value === undefined) throw new Error(`Set ${name} (see the top of scamper.ts)`)
  return value
}

export const SCAMPER_URL = setting('SCAMPER_URL')
export const FILES_URL = `${SCAMPER_URL}/api/v1/fs/files`
export const PROJECTS_URL = `${SCAMPER_URL}/api/v1/projects`

/** The names of those to run in, for a machine that does not have them all. */
export const BROWSERS =
  (process.env.SCAMPER_BROWSERS ?? 'chromium firefox webkit').split(' ')

export async function openBrowser(name: string): Promise<Browser> {
  const type = [chromium, firefox, webkit].find((each) => each.name() === name)
  if (type === undefined) throw new Error(`No such browser: ${name}`)
  const server = process.env.SCAMPER_BROWSER_SERVER
  return server === undefined ? type.launch() : type.connect(server)
}

/** @returns a computer of its own, which takes the test server's certificate */
export const newComputer = (browser: Browser): Promise<BrowserContext> =>
  browser.newContext({ ignoreHTTPSErrors: true })

/** @returns a page at a computer of its own, where `email` is signed in */
export async function signIn(
  browser: Browser,
  email = setting('SCAMPER_EMAIL'),
): Promise<Page> {
  const context = await newComputer(browser)
  // Not on the page, which first needs files of its own in the browser. WebKit has
  // none in a context like this one, as in Safari's private windows.
  const signedIn = await context.request.post(`${SCAMPER_URL}/api/auth/sign-in/email`, {
    headers: { origin: SCAMPER_URL },
    data: { email, password: setting('SCAMPER_PASSWORD') },
  })
  expect(signedIn.status()).toBe(200)
  return context.newPage()
}

/** Signs in with the dialog that `page` shows. */
export async function signInByHand(
  page: Page,
  email = setting('SCAMPER_EMAIL'),
  password = setting('SCAMPER_PASSWORD'),
): Promise<void> {
  const dialog = page.getByRole('dialog', { name: 'Sign in to Scamper' })
  await dialog.getByLabel('Email').fill(email)
  await dialog.getByLabel('Password').fill(password)
  await dialog.getByRole('button', { name: 'Sign in' }).click()
}

/** Opens Scamper on `page`, and waits until it has the files. */
export async function start(page: Page, query = ''): Promise<void> {
  // Chromium drops what it is loading when a network of this computer comes or goes, as
  // one does with each container that is started.
  const dropped = new Set<string>()
  const onFailure = (request: Request) => {
    if (request.failure()?.errorText === 'net::ERR_NETWORK_CHANGED') dropped.add(request.url())
  }
  page.on('requestfailed', onFailure)
  do {
    dropped.clear()
    await page.goto(`${SCAMPER_URL}/${query}`)
      .catch((error: unknown) => { if (dropped.size === 0) throw error })
  } while (dropped.size > 0)
  page.off('requestfailed', onFailure)
  await page.getByRole('button', { name: 'Sign out' }).waitFor()
  await page.locator('.loading').waitFor({ state: 'hidden' })
}

/** Closes whatever dialog is up. */
export async function dismiss(page: Page): Promise<void> {
  if (await page.locator('dialog[open]').count() > 0) await page.keyboard.press('Escape')
}

export const openFile = (page: Page, name: string) =>
  page.getByRole('button', { name: `Open ${name}` }).click()

/** @returns the text that the editor in `where` shows, without the names at the cursors */
export const textOf = (where: Page | Locator) =>
  where.locator('.cm-content').first().evaluate((content) => {
    const copy = content.cloneNode(true) as HTMLElement
    for (const cursor of copy.querySelectorAll('.cm-ySelectionCaret')) cursor.remove()
    return [...copy.querySelectorAll('.cm-line')].map((line) => line.textContent).join('\n')
  })

/** Waits until the editor in `where` shows `text`. */
export const shows = (where: Page | Locator, text: string) =>
  expect.poll(() => textOf(where), { timeout: 30_000 }).toBe(text)

export const saveState = (page: Page) => page.locator('.save-state').innerText()

export const isSaved = (page: Page) =>
  expect.poll(() => saveState(page), { timeout: 30_000 }).toBe('Saved')

/** @returns what whoever is signed in on `page` is called */
export async function nameOf(page: Page): Promise<string> {
  const session = await page.request.get(`${SCAMPER_URL}/api/auth/get-session`)
  return ((await session.json()) as { user: { name: string } }).user.name
}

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
