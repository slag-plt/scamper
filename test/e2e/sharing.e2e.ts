// Two people who have a project together (#903).

import type { Locator, Page } from 'playwright'
import { beforeAll, beforeEach, expect, test } from 'vitest'

import {
  createFile, dismiss, isLoaded, isSaved, newComputer, openFile, projectShown, shows, signIn,
  signInByHand, start, startWith, type,
} from './scamper'
import {
  makeProject, putFile, removeFiles, removeProject, scratchOf, shareWith, storedIn, student,
} from './server'

const OWNER = student(1)
const PARTNER = student(2)
const TEXT = '; one\n; two'

let owner: Page
let partner: Page
/** The owner's project, which has the file lab.scm. */
let lab: string

beforeAll(async () => {
  owner = await signIn(OWNER)
  partner = await signIn(PARTNER)
})

beforeEach(async () => {
  lab = await makeProject(owner, 'Lab 3', { 'lab.scm': TEXT })
  await start(owner, `?project=${lab}`)
  await dismiss(owner)
  return () => removeProject(owner, lab)
})

/** @returns what a file of the project has in it, or null if there is none */
const stored = (name: string) => storedIn(owner, name, lab)

/** Waits until `page` is that of the IDE for the project. */
const isThere = (page: Page) => page.waitForURL(`**/index.html?project=${lab}`)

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

/** Follows a link, and joins the project. */
async function join(page: Page, link: string) {
  await page.goto(link)
  await page.getByRole('button', { name: 'Join' }).click()
  await isThere(page)
}

/** Follows a link as the partner, joins, and opens the file. */
async function follow(link: string) {
  await join(partner, link)
  await isLoaded(partner)
  await dismiss(partner)
  await openFile(partner, 'lab.scm')
  await shows(partner, TEXT)
}

/** Has both edit the project, and the partner open the file. */
async function openTogether() {
  await shareWith(partner, owner, lab)
  await startWith(partner, 'lab.scm', TEXT, `?project=${lab}`)
}

async function replaceText(page: Page, text: string) {
  await page.locator('.cm-line').first().click()
  await page.keyboard.press('ControlOrMeta+A')
  await page.keyboard.type(text)
  await shows(page, text)
}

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

test('both type into a file, and both have everything', async () => {
  await openFile(owner, 'lab.scm')
  await follow(await share('edit'))
  await partner.getByText(`from ${OWNER}`).waitFor()
  await owner.getByText(`with ${PARTNER}`).waitFor()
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
  await openTogether()
  await type(partner, 2, '!')
  await partner.keyboard.press('Shift+Home')
  const here = owner.getByRole('list', { name: 'Also in this file' })
  await here.getByText(PARTNER).waitFor()
  await partner.getByRole('list', { name: 'Also in this file' }).getByText(OWNER).waitFor()

  const second = owner.locator('.cm-line').nth(1)
  const flag = second.locator('.cm-ySelectionInfo')
  expect(await flag.innerText()).toBe(PARTNER)
  await expect.poll(() => owner.locator('.cm-ySelection').innerText()).toBe('; two!')
  const colorOf = (element: Locator) =>
    element.evaluate((node) => getComputedStyle(node).backgroundColor)
  expect(await colorOf(flag)).toBe(await colorOf(here.getByText(PARTNER)))
  // One's own is not there.
  expect(await owner.locator('.cm-ySelectionInfo').count()).toBe(1)

  await openFile(owner, 'lab.scm')
  const computer = partner.context()
  await partner.close()
  await here.waitFor({ state: 'detached' })
  await flag.waitFor({ state: 'detached' })
  partner = await computer.newPage()
})

test('a file that one makes is there for a program of the other', async () => {
  await openTogether()
  await openFile(owner, 'lab.scm')
  await createFile(owner, 'helper.scm')
  await replaceText(owner, '(export answer)\n(define answer "from the owner")')
  await isSaved(owner)

  await partner.getByRole('button', { name: 'Open helper.scm' }).waitFor()
  await replaceText(partner, '(import "helper.scm")\nanswer')
  await partner.keyboard.press('ControlOrMeta+Enter')
  await expect.poll(() => partner.locator('.output-container').innerText(), { timeout: 30_000 })
    .toContain('from the owner')
})

test('someone who is removed while typing loses the project, and not the text', async () => {
  await openTogether()
  // Where the text of an earlier test can be, whose project went as it was open here.
  await removeFiles(partner, 'lab.scm')
  const lastText = await watchText(partner)
  const letters = 'abcdefghijklmnopqrstuvwxyz'.repeat(3)
  // The page may leave before they are all typed.
  const typing = type(partner, 1, ` ${letters}`).catch(() => undefined)
  await expect.poll(() => stored('lab.scm')).toContain('abc')
  const dialog = await openSharing()
  await dialog.getByRole('button', { name: `Remove ${PARTNER}` }).click()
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
  await shows(owner, TEXT)
  await type(owner, 2, ' and more')
  await shows(partner, '; one\n; two and more')
  await expect.poll(() => stored('lab.scm')).toBe('; one\n; two and more')
  expect(await partner.getByRole('button', { name: 'Create file' }).isDisabled()).toBe(true)
})

test('a file of Scratch becomes a project of both', async () => {
  await removeProject(owner, lab)
  await putFile(owner, 'part.scm', TEXT)
  await putFile(owner, 'task.scm', '(import "part.scm")\n; two')
  // Until then there is no open file to share.
  await startWith(
    owner, 'task.scm', '(import "part.scm")\n; two', `?project=${await scratchOf(owner)}`)
  await owner.getByRole('button', { name: 'Share…' }).click()
  const dialog = owner.getByRole('dialog', { name: 'Share task.scm' })
  await dialog.getByText('part.scm').waitFor()
  await dialog.getByRole('textbox').fill('Lab 3')
  await dialog.getByRole('button', { name: 'Move and Share…' }).click()

  const sharing = owner.getByRole('dialog', { name: 'Share Lab 3' })
  const link = sharing.getByRole('group', { name: 'Link to edit' })
  await link.getByRole('button', { name: 'Create link' }).click()
  lab = projectShown(owner) ?? ''
  await join(partner, await link.getByRole('textbox').inputValue())
  // The dialog is open over the file.
  await sharing.getByText(`${PARTNER} can edit`).waitFor()
  await sharing.getByRole('button', { name: 'Done' }).click()

  await openFile(partner, 'task.scm')
  await type(owner, 2, ' together')
  await shows(partner, '(import "part.scm")\n; two together')
  expect(await stored('part.scm')).toBe(TEXT)
  expect([await storedIn(owner, 'task.scm'), await storedIn(owner, 'part.scm')])
    .toEqual([null, TEXT])
})

test('a link asks to sign in, and is dead once it has ended', async () => {
  const link = await share('edit')
  const page = await (await newComputer()).newPage()
  await page.goto(link)
  await page.getByText('Sign in to open the project that is shared with you.').waitFor()
  await signInByHand(page, PARTNER)
  await page.getByText(`${OWNER} shares this project with you.`).waitFor()
  await page.getByRole('button', { name: 'Join' }).click()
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
