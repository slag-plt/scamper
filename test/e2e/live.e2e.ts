// One student at two computers, with the same file open on both (#902).
//
// See `scamper.ts` for what it needs. Stops and starts the server with `docker compose`,
// so the variables that name the stack have to be set as well, if it is not the one of
// this folder.

import { execFileSync } from 'node:child_process'
import type { Browser, Page, WebSocketRoute } from 'playwright'
import { afterAll, beforeAll, beforeEach, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  dismiss,
  FILES_URL,
  openBrowser,
  putFile,
  saveState,
  SCAMPER_URL,
  shows,
  signIn,
  start,
  storedIn,
  textOf,
  type,
} from './scamper'

const compose = (...args: string[]) =>
  execFileSync('docker', ['compose', ...args], { stdio: 'pipe' })

/** Waits until the server answers, after it was started. */
const isUp = () =>
  expect.poll(() => fetch(`${SCAMPER_URL}/api/v1/health`).then(({ ok }) => ok, () => false),
    { timeout: 60_000 }).toBe(true)

const COPY = 'lab (from this browser).scm'

/** What the file drawer says on a network that lets no WebSocket through. */
const CUT_OFF = /^This network lets no live connection through/

describe.each(BROWSERS)('two computers with %s', (name) => {
  let browser: Browser
  let here: Page
  let there: Page

  beforeAll(async () => {
    browser = await openBrowser(name)
    here = await signIn(browser)
    there = await signIn(browser)
  })

  afterAll(async () => { await browser.close() })

  /** Signs in at a new computer in place of the one with `page`. */
  async function signInAgain(page: Page): Promise<Page> {
    await page.context().close()
    return signIn(browser)
  }

  /**
   * Has a new computer here, on a network that can block WebSockets.
   * @returns a function that says whether it does, from now on
   */
  async function moveHere(): Promise<(isBlocked: boolean) => void> {
    here = await signInAgain(here)
    const open = new Set<WebSocketRoute>()
    let isBlocked = false
    await here.context().routeWebSocket(/\/api\/v1\/live/, (socket) => {
      if (isBlocked) {
        void socket.close()
        return
      }
      const server = socket.connectToServer()
      for (const each of [socket, server]) open.add(each)
    })
    return (isNow) => {
      isBlocked = isNow
      if (isBlocked) for (const each of open) void each.close()
      open.clear()
    }
  }

  /** Opens Scamper here with the file `lab.scm`. */
  async function openHere() {
    await start(here)
    await dismiss(here)
    await here.getByRole('button', { name: 'Open lab.scm' }).click()
    await shows(here, '; one\n; two\n; three')
  }

  /** Waits until both computers show `expected`, and say that it is saved. */
  async function bothSaved(expected: string) {
    for (const page of [here, there]) {
      await expect.poll(() => textOf(page), { timeout: 60_000 }).toBe(expected)
      await expect.poll(() => saveState(page), { timeout: 60_000 }).toBe('Saved')
    }
    expect(await storedIn(here, 'lab.scm')).toBe(expected)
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

  beforeEach(async () => {
    for (const name of [COPY, 'moved/lab.scm']) {
      await here.request.delete(`${FILES_URL}/${encodeURIComponent(name)}`)
    }
    await putFile(here, 'lab.scm', '; one\n; two\n; three')
    await putFile(here, 'other.scm', '')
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
    await expect.poll(() => storedIn(there, 'lab.scm'), { timeout: 60_000 }).toBe(others)
    await start(here)
    await here.getByRole('dialog', { name: 'Changed in two places' }).waitFor()
    expect(await storedIn(there, COPY)).toBe('; one kept\n; two\n; three')
    expect(await storedIn(there, 'lab.scm')).toBe(others)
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
      // Or it says that it cannot keep files in the browser, see `signIn`.
      await tab.getByRole('button', { name: 'Sign in', exact: true })
        .or(tab.getByText('Scamper cannot keep files in this browser')).waitFor()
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

  test('without WebSockets a file is only to look at, until they get through', async () => {
    const block = await moveHere()
    block(true)
    await openHere()
    await here.getByText(CUT_OFF).waitFor()
    const text = here.locator('.cm-content').first()
    expect(await text.getAttribute('aria-readonly')).toBe('true')
    await type(here, 1, ' lost')
    expect(await textOf(here)).toBe('; one\n; two\n; three')
    // It shows what others have saved, like any page that one comes back to.
    await type(there, 3, ' typed there')
    await expect.poll(() => saveState(there)).toBe('Saved')
    await here.evaluate(() => { window.dispatchEvent(new Event('focus')) })
    await shows(here, '; one\n; two\n; three typed there')

    block(false)
    await here.getByText(CUT_OFF).waitFor({ state: 'hidden' })
    await expect.poll(() => text.getAttribute('aria-readonly')).toBeNull()
    await type(here, 1, ' typed here')
    await bothSaved('; one typed here\n; two\n; three typed there')
  })

  test('WebSockets are blocked while both type, and nothing is lost', async () => {
    const block = await moveHere()
    await openHere()
    await type(here, 1, ' before')
    await bothSaved('; one before\n; two\n; three')
    block(true)
    await type(here, 1, ' and after')
    await here.getByText(CUT_OFF).waitFor()
    expect(await saveState(here)).toBe('Not saved yet')
    await type(here, 1, ' that')
    await type(there, 3, ' after')
    block(false)
    await bothSaved('; one before and after that\n; two\n; three after')
  })

  test.each([
    ['deleted', null, 'Your changes are saved', 'lab.scm'],
    ['replaced', '; new', 'Changed in two places', COPY],
  ])('what was typed meanwhile is saved if the file was %s', async (how, by, title, place) => {
    const block = await moveHere()
    await openHere()
    block(true)
    // If the history had it from an earlier run, there would be nothing to save.
    const edit = ` at ${Date.now()}, before it was ${how}`
    await type(here, 1, edit)
    const mine = `; one${edit}\n; two\n; three`
    if (by === null) await there.request.delete(`${FILES_URL}/lab.scm`)
    else await putFile(there, 'lab.scm', by)
    block(false)
    await here.getByRole('dialog', { name: title }).waitFor()
    await dismiss(here)
    await shows(here, mine)
    expect(await storedIn(here, place)).toBe(mine)
    if (by !== null) expect(await storedIn(here, 'lab.scm')).toBe(by)
    // And one can go on there.
    await type(here, 3, ' and on')
    await expect.poll(() => storedIn(here, place)).toBe(`${mine} and on`)
  })
})
