// One student at two computers, with the same file open on both (#902).
//
// Needs the compose stack, and an account in it:
// SCAMPER_URL, SCAMPER_EMAIL and SCAMPER_PASSWORD. Stops and starts its server with
// `docker compose`, so the variables that name the stack have to be set as well, if it
// is not the one of this folder.

import { execFileSync } from 'node:child_process'
import { chromium, firefox, webkit, type Browser, type Page } from 'playwright'
import { afterAll, beforeAll, beforeEach, describe, expect, test } from 'vitest'

const setting = (name: string): string => {
  const value = process.env[name]
  if (value === undefined) throw new Error(`Set ${name} (see the top of this file)`)
  return value
}
const SCAMPER_URL = setting('SCAMPER_URL')
const FILES_URL = `${SCAMPER_URL}/api/v1/fs/files`

/** The names of those to run in, for a machine that does not have them all. */
const BROWSERS = (process.env.SCAMPER_BROWSERS ?? 'chromium firefox webkit').split(' ')

const compose = (...args: string[]) =>
  execFileSync('docker', ['compose', ...args], { stdio: 'pipe' })

/** Starts the server again with live editing `on` or `off`. */
const setLive = (live: 'on' | 'off') =>
  execFileSync('docker', ['compose', 'up', '-d', '--no-build', '--no-deps', 'server'], {
    stdio: 'pipe',
    env: { ...process.env, SCAMPER_LIVE: live },
  })

/** Waits until the server answers, after it was started. */
const isUp = () =>
  expect.poll(() => fetch(`${SCAMPER_URL}/api/v1/health`).then(({ ok }) => ok, () => false),
    { timeout: 60_000 }).toBe(true)

const COPY = 'lab (from this browser).scm'

describe.each(BROWSERS)('two computers with %s', (name) => {
  let browser: Browser
  let here: Page
  let there: Page

  beforeAll(async () => {
    const type = [chromium, firefox, webkit].find((each) => each.name() === name)
    if (type === undefined) throw new Error(`No such browser: ${name}`)
    const server = process.env.SCAMPER_BROWSER_SERVER
    browser = await (server === undefined ? type.launch() : type.connect(server))
    here = await signIn()
    there = await signIn()
  })

  afterAll(async () => { await browser.close() })

  /** Opens Scamper, signed in, as at a computer of its own. */
  async function signIn(): Promise<Page> {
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

  /** Signs in at a new computer in place of the one with `page`. */
  async function signInAgain(page: Page): Promise<Page> {
    await page.context().close()
    return signIn()
  }

  /** Opens Scamper on `page`, and waits until it has the files. */
  async function start(page: Page) {
    await page.goto(SCAMPER_URL)
    await page.getByRole('button', { name: 'Sign out' }).waitFor()
    await page.locator('.loading').waitFor({ state: 'hidden' })
  }

  /** Closes whatever dialog is up. */
  async function dismiss(page: Page) {
    if (await page.locator('dialog[open]').count() > 0) await page.keyboard.press('Escape')
  }

  const textOf = (page: Page) =>
    page.locator('.cm-content').first().evaluate((content) =>
      [...content.querySelectorAll('.cm-line')].map((line) => line.textContent).join('\n'))

  const saveState = (page: Page) => page.locator('.save-state').innerText()

  /** Waits until both computers show `expected`, and say that it is saved. */
  async function bothSaved(expected: string) {
    for (const page of [here, there]) {
      await expect.poll(() => textOf(page), { timeout: 60_000 }).toBe(expected)
      await expect.poll(() => saveState(page), { timeout: 60_000 }).toBe('Saved')
    }
    const response = await here.request.get(`${FILES_URL}/lab.scm`)
    expect(await response.text()).toBe(expected)
  }

  const storedIn = async (name: string) => {
    const response = await there.request.get(`${FILES_URL}/${encodeURIComponent(name)}`)
    return response.ok() ? response.text() : null
  }

  /** Types here while the server is down, and closes the page for a new one. */
  async function typeAndLeave(text: string) {
    compose('kill', 'server')
    await type(here, 1, text)
    await expect.poll(() => saveState(here)).toBe('Not saved yet')
    await expect.poll(() => here.evaluate(() => JSON.stringify(localStorage))).toContain(text)
    const context = here.context()
    await here.close()
    here = await context.newPage()
    compose('start', 'server')
    await isUp()
  }

  /** Types at the end of the `line`th line, from 1. */
  async function type(page: Page, line: number, text: string) {
    await page.locator('.cm-line').nth(line - 1).click()
    await page.keyboard.press('End')
    await page.keyboard.type(text, { delay: 20 })
  }

  beforeEach(async () => {
    const { request } = here
    const headers = { 'Content-Type': 'application/octet-stream', 'Scamper-Client': 'e2e' }
    for (const name of [COPY, 'moved/lab.scm']) {
      await request.delete(`${FILES_URL}/${encodeURIComponent(name)}`)
    }
    for (const [file, data] of [['lab.scm', '; one\n; two\n; three'], ['other.scm', '']]) {
      await request.delete(`${FILES_URL}/${file}`)
      const saved = await request.put(`${FILES_URL}/${file}`, { headers, data })
      expect(saved.status()).toBe(204)
    }
    for (const page of [here, there]) {
      await start(page)
      await dismiss(page)
      await page.getByRole('button', { name: 'Open lab.scm' }).click()
      await expect.poll(() => textOf(page)).toBe('; one\n; two\n; three')
    }
  })

  test('both type at once, and both have everything', async () => {
    await Promise.all([
      type(here, 1, ' typed here'),
      type(there, 3, ' typed there'),
    ])
    await bothSaved('; one typed here\n; two\n; three typed there')

    // Undoing takes back what was typed here, and not what was typed there.
    await here.keyboard.press('ControlOrMeta+z')
    await bothSaved('; one\n; two\n; three typed there')
  })

  test('the server is killed while both type, and nothing is lost', async () => {
    await Promise.all([type(here, 1, ' before'), type(there, 3, ' before')])
    compose('kill', 'server')
    await type(here, 1, ' and after')
    await type(there, 2, ' after')
    await expect.poll(() => saveState(here)).toBe('Not saved yet')
    compose('start', 'server')
    await bothSaved('; one before and after\n; two after\n; three before')
  })

  test('typing goes on where it was while the file is moved', async () => {
    const letters = 'abcdefghijklmnopqrstuvwxyz'.repeat(2)
    const typing = type(here, 1, letters)
    await expect.poll(() => textOf(here)).toContain('def')
    const moved = await there.request.post(`${SCAMPER_URL}/api/v1/fs/rename`, {
      headers: { 'Scamper-Client': 'e2e' },
      data: { from: 'lab.scm', to: 'moved/lab.scm' },
    })
    expect(moved.ok()).toBe(true)
    await typing
    await expect.poll(() => saveState(here)).toBe('Saved')
    expect(await textOf(here)).toBe(`; one${letters}\n; two\n; three`)
  })

  test('edits are saved that a page could not send before it was closed', async () => {
    await typeAndLeave(' kept')
    await start(here)
    await here.getByRole('dialog', { name: 'Your changes are saved' }).waitFor()
    await dismiss(here)
    await here.getByRole('button', { name: 'Open lab.scm' }).click()
    await bothSaved('; one kept\n; two\n; three')
  })

  test('they go to a copy if the file was changed meanwhile', async () => {
    await typeAndLeave(' kept')
    await type(there, 3, ' typed there')
    const others = '; one\n; two\n; three typed there'
    await expect.poll(() => storedIn('lab.scm'), { timeout: 60_000 }).toBe(others)
    await start(here)
    await here.getByRole('dialog', { name: 'Changed in two places' }).waitFor()
    expect(await storedIn(COPY)).toBe('; one kept\n; two\n; three')
    expect(await storedIn('lab.scm')).toBe(others)
  })

  test('live editing is switched off and on, and one can go on typing', async () => {
    try {
      setLive('off')
      await type(here, 1, ' as a whole')
      const expected = '; one as a whole\n; two\n; three'
      await expect.poll(() => storedIn('lab.scm'), { timeout: 60_000 }).toBe(expected)
      await expect.poll(() => saveState(here)).toBe('Saved')
      expect([await textOf(here), await storedIn(COPY)]).toEqual([expected, null])
    } finally {
      setLive('on')
    }
    await isUp()
    for (const page of [here, there]) {
      await start(page)
      await dismiss(page)
      await page.getByRole('button', { name: 'Open lab.scm' }).click()
    }
    await type(here, 2, ' live')
    await bothSaved('; one as a whole\n; two live\n; three')
  })

  test('two tabs of one browser are like two computers, except for who is signed in', async () => {
    const tab = await here.context().newPage()
    try {
      await start(tab)
      await dismiss(tab)
      await tab.getByRole('button', { name: 'Open lab.scm' }).click()
      await expect.poll(() => textOf(tab)).toBe('; one\n; two\n; three')
      await Promise.all([type(here, 1, ' here'), type(tab, 3, ' in the tab')])
      await bothSaved('; one here\n; two\n; three in the tab')
      expect(await tab.locator('dialog[open]').count()).toBe(0)

      await here.request.post(`${SCAMPER_URL}/api/auth/sign-out`, {
        headers: { origin: SCAMPER_URL }, data: {},
      })
      await here.evaluate(() => { localStorage.setItem('scamper-account-changed', 'now') })
      await tab.getByRole('button', { name: 'Sign in' }).waitFor()
    } finally {
      await tab.close()
      here = await signInAgain(here)
    }
  })

  test('a page is refused the files of whoever has signed in since', async () => {
    const files = (account: string) =>
      here.request.get(FILES_URL, { headers: { 'Scamper-Account': account } })
    expect((await files('somebody else')).status()).toBe(401)
    const session = await here.request.get(`${SCAMPER_URL}/api/auth/get-session`)
    const { user } = (await session.json()) as { user: { id: string } }
    expect((await files(user.id)).status()).toBe(200)
  })

  test('an edit made just before opening another file is saved', async () => {
    await type(here, 2, ' quick')
    await here.getByRole('button', { name: 'Open other.scm' }).click()
    await expect.poll(() => textOf(here)).toBe('')
    await here.getByRole('button', { name: 'Open lab.scm' }).click()
    await bothSaved('; one\n; two quick\n; three')
  })
})
