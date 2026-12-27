// Two people who have a project together (#903). See `scamper.ts` for what it needs.

import type { Browser, Locator, Page } from 'playwright'
import { afterAll, beforeAll, beforeEach, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  dismiss,
  FILES_URL,
  openBrowser,
  putFile,
  saveState,
  SCAMPER_URL,
  setting,
  signIn,
  signInByHand,
  start,
  storedIn,
  textOf,
  type,
} from './scamper'

const PARTNER = setting('SCAMPER_PARTNER')
const PROJECTS_URL = `${SCAMPER_URL}/api/v1/projects`

describe.each(BROWSERS)('two people with %s', (browserName) => {
  let browser: Browser
  let owner: Page
  let partner: Page
  /** What they are called, for the other to see. */
  let names: { owner: string; partner: string }
  /** The owner's project, which has the file lab.scm. */
  let lab: string | undefined

  beforeAll(async () => {
    browser = await openBrowser(browserName)
    owner = await signIn(browser)
    partner = await signIn(browser, PARTNER)
    names = { owner: await nameOf(owner), partner: await nameOf(partner) }
  })

  afterAll(async () => {
    await remove()
    await browser.close()
  })

  beforeEach(async () => {
    await remove()
    const made = await owner.request.post(PROJECTS_URL, { data: { name: 'Lab 3' } })
    lab = ((await made.json()) as { id: string }).id
    await put('lab.scm', '; one\n; two')
    await start(owner, `?project=${lab}`)
    await dismiss(owner)
  })

  async function nameOf(page: Page): Promise<string> {
    const session = await page.request.get(`${SCAMPER_URL}/api/auth/get-session`)
    return ((await session.json()) as { user: { name: string } }).user.name
  }

  /** Deletes the project of the last test, which nobody else may have for that. */
  async function remove() {
    if (lab === undefined) return
    await owner.request.delete(`${PROJECTS_URL}/${lab}/sharing`)
    await owner.request.delete(`${PROJECTS_URL}/${lab}`)
  }

  const address = (name: string) =>
    `${PROJECTS_URL}/${lab ?? ''}/fs/files/${encodeURIComponent(name)}`

  /** Waits until `page` is that of the IDE for the project. */
  const isThere = (page: Page) => page.waitForURL(`**/index.html?project=${lab ?? ''}`)

  /** Saves a file of the project, as the owner. */
  async function put(name: string, data: string) {
    const headers = { 'Content-Type': 'application/octet-stream', 'Scamper-Client': 'e2e' }
    expect((await owner.request.put(address(name), { headers, data })).status()).toBe(204)
  }

  /** @returns what a file of the project has in it, or null if there is none */
  async function stored(name: string): Promise<string | null> {
    const response = await owner.request.get(address(name))
    return response.ok() ? response.text() : null
  }

  async function openSharing() {
    await owner.getByRole('button', { name: 'Share…' }).click()
    return owner.getByRole('dialog', { name: 'Share Lab 3' })
  }

  /** Makes a link to the project, by clicking, and returns its address. */
  async function share(access: 'edit' | 'view'): Promise<string> {
    const dialog = await openSharing()
    const link = dialog.getByRole('group', { name: `Link to ${access}` })
    await link.getByRole('button', { name: 'Create link' }).click()
    const url = await link.getByRole('textbox').inputValue()
    // The button that had it is gone.
    await expect.poll(() => link.getByRole('textbox').evaluate((field) =>
      field === document.activeElement)).toBe(true)
    await dialog.getByRole('button', { name: 'Done' }).click()
    return url
  }

  const openFile = (page: Page, name: string) =>
    page.getByRole('button', { name: `Open ${name}` }).click()

  async function replaceText(page: Page, text: string) {
    await page.locator('.cm-line').first().click()
    await page.keyboard.press('ControlOrMeta+A')
    await page.keyboard.type(text)
    await shows(page, text)
  }

  const shows = (page: Page, text: string) =>
    expect.poll(() => textOf(page), { timeout: 30_000 }).toBe(text)

  /** @returns what then gives the last text of lab.scm that the editor of `page` had */
  async function watchText(page: Page): Promise<() => Promise<string>> {
    const text = await page.locator('.cm-content').first().evaluateHandle((content) => {
      const last = { text: '' }
      new MutationObserver(() => {
        const copy = content.cloneNode(true) as HTMLElement
        for (const cursor of copy.querySelectorAll('.cm-ySelectionCaret')) cursor.remove()
        const lines = [...copy.querySelectorAll('.cm-line')].map((line) => line.textContent)
        // Not what it says once the file is closed.
        if (lines.at(-1) === '; two') last.text = lines.join('\n')
      }).observe(content, { childList: true, subtree: true, characterData: true })
      return last
    })
    return () => text.evaluate((last) => last.text)
  }

  const isSaved = (page: Page) =>
    expect.poll(() => saveState(page), { timeout: 30_000 }).toBe('Saved')

  /** Follows a link as the partner, and opens the file. */
  async function follow(link: string) {
    await partner.goto(link)
    await isThere(partner)
    await partner.locator('.loading').waitFor({ state: 'hidden' })
    await dismiss(partner)
    await openFile(partner, 'lab.scm')
    await shows(partner, '; one\n; two')
  }

  test('both type into a file, and both have everything', async () => {
    await openFile(owner, 'lab.scm')
    await follow(await share('edit'))
    await partner.getByText(`from ${names.owner}`).waitFor()
    await owner.getByText(`with ${names.partner}`).waitFor()
    await Promise.all([type(owner, 1, ' from the owner'), type(partner, 2, ' from a partner')])
    const expected = '; one from the owner\n; two from a partner'
    for (const page of [owner, partner]) {
      await shows(page, expected)
      await isSaved(page)
    }
    expect(await stored('lab.scm')).toBe(expected)
  })

  test('each sees where the other is, by name and color, for as long as they are there', async () => {
    await openFile(owner, 'lab.scm')
    await follow(await share('edit'))
    await type(partner, 2, '!')
    await partner.keyboard.press('Shift+Home')
    const here = owner.getByRole('list', { name: 'Also in this file' })
    await here.getByText(names.partner).waitFor()
    await partner.getByRole('list', { name: 'Also in this file' })
      .getByText(names.owner).waitFor()

    const second = owner.locator('.cm-line').nth(1)
    const flag = second.locator('.cm-ySelectionInfo')
    expect(await flag.innerText()).toBe(names.partner)
    await expect.poll(() => owner.locator('.cm-ySelection').innerText()).toBe('; two!')
    const colorOf = (element: Locator) =>
      element.evaluate((node) => getComputedStyle(node).backgroundColor)
    expect(await colorOf(flag)).toBe(await colorOf(here.getByText(names.partner)))
    // One's own is not there.
    expect(await owner.locator('.cm-ySelectionInfo').count()).toBe(1)

    await openFile(owner, 'lab.scm')
    await partner.close()
    await here.waitFor({ state: 'detached' })
    await flag.waitFor({ state: 'detached' })
    partner = await signIn(browser, PARTNER)
  })

  test('a file that one makes is there for a program of the other', async () => {
    await follow(await share('edit'))
    await openFile(owner, 'lab.scm')
    await owner.getByRole('button', { name: 'Create file' }).click()
    await owner.getByRole('dialog').getByRole('textbox').fill('helper.scm')
    await owner.keyboard.press('Enter')
    await shows(owner, '; helper.scm')
    await replaceText(owner, '(export answer)\n(define answer "from the owner")')
    await isSaved(owner)

    await partner.getByRole('button', { name: 'Open helper.scm' }).waitFor()
    await replaceText(partner, '(import "helper.scm")\nanswer')
    await partner.keyboard.press('ControlOrMeta+Enter')
    await expect.poll(() => partner.locator('.output-container').innerText(), { timeout: 30_000 })
      .toContain('from the owner')
  })

  test('someone who is removed while typing loses the project, and not the text', async () => {
    await follow(await share('edit'))
    await partner.request.delete(`${FILES_URL}/lab.scm`)
    const lastText = await watchText(partner)
    const letters = 'abcdefghijklmnopqrstuvwxyz'.repeat(3)
    // The page may leave before they are all typed.
    const typing = type(partner, 1, ` ${letters}`).catch(() => undefined)
    await expect.poll(() => stored('lab.scm')).toContain('abc')
    const dialog = await openSharing()
    await dialog.getByRole('button', { name: `Remove ${names.partner}` }).click()
    await dialog.getByText('Nobody but you yet.').waitFor()
    const after = await stored('lab.scm')
    await partner.getByRole('dialog', { name: 'You do not have Lab 3 any more' }).waitFor()
    const seen = await lastText()
    await typing
    while (!partner.url().includes('projects.html')) {
      await dismiss(partner)
      await partner.waitForTimeout(100)
    }
    await partner.getByRole('link', { name: 'Scratch' }).waitFor()
    expect(await partner.getByRole('link', { name: 'Lab 3', exact: true }).count()).toBe(0)
    expect(await stored('lab.scm')).toBe(after)
    // Whatever did not get through is in the partner's own Scratch.
    expect([after, await storedIn(partner, 'lab.scm')]).toContain(seen)
  })

  test('a project to view follows the owner, and takes nothing', async () => {
    await follow(await share('view'))
    await partner.getByText('Read-only').first().waitFor()
    await partner.getByText('view only').waitFor()
    await type(partner, 1, 'x')
    await openFile(owner, 'lab.scm')
    await shows(owner, '; one\n; two')
    await type(owner, 2, ' and more')
    await shows(partner, '; one\n; two and more')
    await expect.poll(() => stored('lab.scm')).toBe('; one\n; two and more')
    expect(await partner.getByRole('button', { name: 'Create file' }).isDisabled()).toBe(true)
  })

  test('a file of Scratch becomes a project of both', async () => {
    await remove()
    await putFile(owner, 'part.scm', '; one\n; two')
    await putFile(owner, 'task.scm', '(import "part.scm")\n; two')
    const all = (await (await owner.request.get(PROJECTS_URL)).json()) as
      { projects: { id: string; isScratch: boolean }[] }
    await start(owner, `?project=${all.projects.find(({ isScratch }) => isScratch)?.id ?? ''}`)
    await dismiss(owner)
    await openFile(owner, 'task.scm')
    // Until then there is no open file to share.
    await shows(owner, '(import "part.scm")\n; two')
    await owner.getByRole('button', { name: 'Share…' }).click()
    const dialog = owner.getByRole('dialog', { name: 'Share task.scm' })
    await dialog.getByText('part.scm').waitFor()
    await dialog.getByRole('textbox').fill('Lab 3')
    await dialog.getByRole('button', { name: 'Move and Share…' }).click()

    const sharing = owner.getByRole('dialog', { name: 'Share Lab 3' })
    const link = sharing.getByRole('group', { name: 'Link to edit' })
    await link.getByRole('button', { name: 'Create link' }).click()
    lab = new URL(owner.url()).searchParams.get('project') ?? undefined
    await partner.goto(await link.getByRole('textbox').inputValue())
    await isThere(partner)
    // The dialog is open over the file.
    await sharing.getByText(`${names.partner} can edit`).waitFor()
    await sharing.getByRole('button', { name: 'Done' }).click()

    await openFile(partner, 'task.scm')
    await type(owner, 2, ' together')
    await shows(partner, '(import "part.scm")\n; two together')
    expect(await stored('part.scm')).toBe('; one\n; two')
    expect([await storedIn(owner, 'task.scm'), await storedIn(owner, 'part.scm')])
      .toEqual([null, '; one\n; two'])
  })

  test('a link asks to sign in, and is dead once it has ended', async () => {
    const link = await share('edit')
    const page = await (await browser.newContext()).newPage()
    await page.goto(link)
    await page.getByText('Sign in to open the project that is shared with you.').waitFor()
    await signInByHand(page, PARTNER)
    await isThere(page)
    await page.getByRole('button', { name: 'Open lab.scm' }).waitFor()
    await page.context().close()

    const dialog = await openSharing()
    await dialog.getByRole('button', { name: 'Stop sharing' }).click()
    await dialog.getByText('Nobody has it by a link any more.').waitFor()
    await partner.goto(link)
    await partner.getByRole('alert').getByText(/link/).waitFor()
    expect(await partner.getByRole('link', { name: 'Lab 3', exact: true }).count()).toBe(0)
  })
})
