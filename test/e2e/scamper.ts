// What the tests in real browsers do with Scamper's pages. Each file that uses this has a
// browser of its own, for as long as it runs. See `server.ts` for the rest.

import { mkdtemp, rm } from 'node:fs/promises'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import {
  chromium,
  firefox,
  webkit,
  type Browser,
  type BrowserContext,
  type BrowserType,
  type Locator,
  type Page,
  type Request,
} from 'playwright'
import { afterAll, expect } from 'vitest'

import { addressOf, SCAMPER_URL, signInWith, storedIn } from './server'

/** What vitest.e2e.config.ts has this file run in: chromium, firefox or webkit. */
export const BROWSER = process.env.SCAMPER_BROWSER ?? ''

function browserType(): BrowserType {
  const type = [chromium, firefox, webkit].find((each) => each.name() === BROWSER)
  if (type === undefined) throw new Error(`No such browser: "${BROWSER}"`)
  return type
}

const browser: Browser = await browserType().launch()
// After what the file itself does at the end, since its hooks are added later.
afterAll(() => browser.close())

/** The certificate is one that nobody else has signed. */
const ANY_CERTIFICATE = { ignoreHTTPSErrors: true }

/**
 * @returns a computer that nobody has used. WebKit keeps no files in the browser on it, as in
 *          Safari's private windows. See `onComputerWithDisk`.
 */
export const newComputer = (): Promise<BrowserContext> => browser.newContext(ANY_CERTIFICATE)

/**
 * Has `work` done on a computer that nobody has used, and that keeps files in all browsers.
 * It is a browser of its own, so it takes longer to start.
 */
export async function onComputerWithDisk(
  work: (computer: BrowserContext) => Promise<void>,
): Promise<void> {
  const profile = await mkdtemp(join(tmpdir(), 'scamper-e2e-'))
  const computer = await browserType().launchPersistentContext(profile, ANY_CERTIFICATE)
  try {
    await work(computer)
  } finally {
    await computer.close()
    await rm(profile, { recursive: true, force: true })
  }
}

/** @returns a page at a computer of its own, where `name` is signed in */
export async function signIn(name: string, password = name): Promise<Page> {
  const computer = await newComputer()
  expect(await signInWith(computer.request, name, password)).toBe(200)
  return computer.newPage()
}

/** Signs in with the dialog that `page` shows. */
export async function signInByHand(page: Page, name: string, password = name): Promise<void> {
  const dialog = page.getByRole('dialog', { name: 'Sign in to Scamper' })
  await dialog.getByLabel('Email').fill(addressOf(name))
  await dialog.getByLabel('Password').fill(password)
  await dialog.getByRole('button', { name: 'Sign in' }).click()
}

/**
 * Opens Scamper on `page`, for someone who is signed in, and waits until it has the files.
 *
 * @param once the name of a dialog that it has to show as well, but only the first time
 */
export async function start(page: Page, query = '', once?: string): Promise<void> {
  // Chromium drops what it is loading when a network of this computer comes or goes, as
  // one does with each container that is started.
  const dropped = new Set<string>()
  const onFailure = (request: Request) => {
    if (request.failure()?.errorText === 'net::ERR_NETWORK_CHANGED') dropped.add(request.url())
  }
  const dialog = page.getByRole('dialog', { name: once })
  const signOut = page.getByRole('button', { name: 'Sign out' })
  let hasSeen = once === undefined
  page.on('requestfailed', onFailure)
  do {
    dropped.clear()
    await page.goto(`${SCAMPER_URL}/${query}`)
      .catch((error: unknown) => { if (dropped.size === 0) throw error })
    if (!hasSeen) {
      // Even a page that lacks something can show it, and then the next one does not.
      await page.waitForLoadState('networkidle', { timeout: 10_000 }).catch(() => undefined)
      hasSeen = await dialog.isVisible()
    }
    // The page asks for the standard library only once it has loaded, and stays blank
    // without it.
    await expect.poll(async () => dropped.size > 0 || await signOut.isVisible(), {
      timeout: 30_000,
    }).toBe(true)
  } while (dropped.size > 0)
  page.off('requestfailed', onFailure)
  await isLoaded(page)
  if (!hasSeen) await dialog.waitFor()
}

/** @returns a page with the IDE, for someone who is not signed in */
export async function openIde(computer: BrowserContext, tab?: Page): Promise<Page> {
  const page = tab ?? await computer.newPage()
  await page.goto(SCAMPER_URL)
  await isLoaded(page)
  await dismiss(page)
  return page
}

/** Waits until the IDE has the files. */
export const isLoaded = (page: Page) => page.locator('.loading').waitFor({ state: 'hidden' })

/** Closes whatever dialog is up. */
export async function dismiss(page: Page): Promise<void> {
  if (await page.locator('dialog[open]').count() > 0) await page.keyboard.press('Escape')
}

export const openFile = (page: Page, name: string) =>
  page.getByRole('button', { name: `Open ${name}` }).click()

/** Opens Scamper on `page` with the file `name`, and waits until the editor shows `text`. */
export async function startWith(page: Page, name: string, text: string, query = ''): Promise<void> {
  await start(page, query)
  await dismiss(page)
  await openFile(page, name)
  await shows(page, text)
}

/** Makes a file by clicking, and waits until the editor has it. */
export async function createFile(page: Page, name: string): Promise<void> {
  await page.getByRole('button', { name: 'Create file' }).click()
  await page.getByRole('dialog').getByRole('textbox').fill(name)
  await page.keyboard.press('Enter')
  await shows(page, `; ${name}\n\n`)
}

/** Makes a project on the page that lists them, which opens it. */
export async function createProject(page: Page, name: string): Promise<void> {
  await page.getByRole('button', { name: 'New Project…' }).click()
  await page.getByRole('dialog').getByRole('textbox').fill(name)
  await page.getByRole('button', { name: 'Create' }).click()
  await page.waitForURL(/index\.html\?project=/)
}

/** Picks something in the menu of a project on that page. */
export async function pickFor(page: Page, project: string, label: string): Promise<void> {
  await page.getByRole('button', { name: `Actions for ${project}` }).click()
  await page.getByRole('menuitem', { name: label }).click()
}

/** @returns the id of the project that `page` shows */
export const projectShown = (page: Page) => new URL(page.url()).searchParams.get('project')

/** @returns the text that the editor in `where` shows, without the names at the cursors */
export const textOf = (where: Page | Locator) =>
  where.locator('.cm-content').first().evaluate((content) => {
    const copy = content.cloneNode(true) as HTMLElement
    for (const cursor of copy.querySelectorAll('.cm-ySelectionCaret')) cursor.remove()
    return [...copy.querySelectorAll('.cm-line')].map((line) => line.textContent).join('\n')
  })

/** Waits until the editor in `where` shows `text`. */
export const shows = (where: Page | Locator, text: string, timeout = 30_000) =>
  expect.poll(() => textOf(where), { timeout }).toBe(text)

export const saveState = (page: Page) => page.locator('.save-state').innerText()

export const isSaved = (page: Page, timeout = 30_000) =>
  expect.poll(() => saveState(page), { timeout }).toBe('Saved')

/** Waits until all `pages` show `text` in the open file, and it is on the server. */
export async function allSaved(pages: Page[], file: string, text: string): Promise<void> {
  // Longer than a page waits before it tries again to reach the server.
  for (const page of pages) {
    await shows(page, text, 60_000)
    await isSaved(page, 60_000)
  }
  expect(await storedIn(pages[0], file)).toBe(text)
}

/** Types at the end of the `line`th line, from 1. */
export async function type(page: Page, line: number, text: string): Promise<void> {
  await page.locator('.cm-line').nth(line - 1).click()
  await page.keyboard.press('End')
  await page.keyboard.type(text, { delay: 20 })
}

/** Has a page ask the server again, as when one comes back to it. */
export const comeBackTo = (page: Page) =>
  page.evaluate(() => window.dispatchEvent(new Event('focus')))

/** Waits until a dialog says that whoever tried to sign in may not. */
export const isRefused = (page: Page) => page.getByText(/invalid|wrong|incorrect/i).waitFor()
