// An instructor, and two students who work on a lab together (#904). See `scamper.ts` for
// what it needs.

import type { Browser, BrowserContext, Locator, Page } from 'playwright'
import { afterAll, afterEach, beforeAll, beforeEach, describe, expect, test } from 'vitest'

import type { Group, LabDetail, LabEntry } from '../../src/fs/labs'
import type { HistoryIndex } from '../../src/history/history'
import {
  BROWSERS,
  dismiss,
  isSaved,
  nameOf,
  openBrowser,
  openFile,
  PROJECTS_URL,
  SCAMPER_URL,
  setting,
  shows,
  signIn,
  start,
  type,
} from './scamper'

const LABS_URL = `${SCAMPER_URL}/api/v1/labs`

describe.each(BROWSERS)('a lab with %s', (browserName) => {
  let browser: Browser
  /** Where each of them is signed in: the instructor, Ann, and Ben. */
  let computers: BrowserContext[]
  let instructor: Page
  let ann: Page
  let ben: Page
  /** What they are called. */
  let names: { instructor: string; ann: string; ben: string }
  /** The instructor's project, which students start with. */
  let starter: { id: string; name: string }

  beforeAll(async () => {
    browser = await openBrowser(browserName)
    // Not for each test, since the server takes only so many sign-ins in a row.
    instructor = await signIn(browser, setting('SCAMPER_INSTRUCTOR'))
    ann = await signIn(browser)
    ben = await signIn(browser, setting('SCAMPER_PARTNER'))
    computers = [instructor, ann, ben].map((page) => page.context())
    names = {
      instructor: await nameOf(instructor),
      ann: await nameOf(ann),
      ben: await nameOf(ben),
    }
  })

  afterAll(async () => { await browser.close() })

  beforeEach(async () => {
    [instructor, ann, ben] = await Promise.all(computers.map((computer) => computer.newPage()))
    const name = `Starter ${Date.now().toString()}`
    starter = { id: (await ask<{ id: string }>(instructor, 'POST', PROJECTS_URL, { name })).id, name }
    const saved = await instructor.request.put(`${PROJECTS_URL}/${starter.id}/fs/files/lab.scm`, {
      headers: { 'Content-Type': 'application/octet-stream', 'Scamper-Client': 'e2e' },
      data: '; one\n; two',
    })
    expect(saved.status()).toBe(204)
  })

  afterEach(async () => {
    for (const page of computers.flatMap((computer) => computer.pages())) await page.close()
    const ofThisTest = (await listLabs()).filter(({ starter: it }) => idOf(it) === starter.id)
    const made = [{ page: instructor, id: starter.id }]
    for (const { id } of ofThisTest) {
      for (const group of (await groupsOf(id))) {
        const isAnns = group.people[0].name === names.ann
        made.push({ page: isAnns ? ann : ben, id: group.id })
      }
      await instructor.request.delete(`${LABS_URL}/${id}`)
    }
    for (const { page, id } of made) {
      // A project that someone else has cannot be deleted.
      await page.request.delete(`${PROJECTS_URL}/${id}/sharing`)
      await page.request.delete(`${PROJECTS_URL}/${id}`)
    }
  })

  /** Asks the server something as whoever is signed in on `page`. */
  async function ask<T>(page: Page, method: string, url: string, data?: object): Promise<T> {
    const response = await page.request.fetch(url, { method, data })
    expect([url, response.status()]).toEqual([url, 200])
    return (await response.json()) as T
  }

  const listLabs = async () =>
    (await ask<{ labs: LabEntry[] }>(instructor, 'GET', LABS_URL)).labs

  const groupsOf = async (lab: string): Promise<Group[]> =>
    (await ask<LabDetail>(instructor, 'GET', `${LABS_URL}/${lab}`)).groups

  const idOf = (it: LabEntry['starter']) => (it === null || it === 'gone' ? undefined : it.id)

  /** @returns the names of those who edited lab.scm, for each version of it */
  async function versionsOf(project: string): Promise<string[][]> {
    const url = `${PROJECTS_URL}/${project}/history/files/lab.scm`
    const { snapshots } = await ask<HistoryIndex>(ann, 'GET', url)
    return snapshots.map(({ authors = [] }) => authors.map(({ name }) => name).sort())
  }

  /** Has Ann start a lab, and Ben join them. @returns the ids of the lab and the project */
  async function beginTogether(): Promise<{ lab: string; project: string }> {
    const { id: lab, link } =
      await ask<LabEntry>(instructor, 'POST', LABS_URL, { name: 'Lab 3', starter: starter.id })
    const { id: project } = await ask<{ id: string }>(ann, 'POST', `${LABS_URL}/start`, { link })
    const sharing = await ask<{ links: { edit: string } }>(
      ann, 'PUT', `${PROJECTS_URL}/${project}/sharing/links/edit`)
    await ask(ben, 'POST', `${PROJECTS_URL}/join`, { link: sharing.links.edit })
    return { lab, project }
  }

  /** Opens lab.scm on the page of a student. */
  async function openLab(page: Page, project: string) {
    await start(page, `?project=${project}`)
    await dismiss(page)
    await openFile(page, 'lab.scm')
    await shows(page, '; one\n; two')
  }

  /** @returns the tile of Ann and Ben on the instructor's page */
  async function openTiles(lab: string): Promise<Locator> {
    await instructor.goto(`${SCAMPER_URL}/labs.html?lab=${lab}`)
    const tiles = instructor.getByRole('list', { name: 'Groups' }).locator(':scope > li')
    await tiles.first().waitFor()
    expect(await tiles.count()).toBe(1)
    return tiles.first()
  }

  /** Clicks a tile. @returns the dialog */
  async function preview(tile: Locator): Promise<Locator> {
    await tile.click()
    const dialog =
      instructor.getByRole('dialog', { name: `${names.ann} and ${names.ben} · Lab 3` })
    // Or pressing Enter twice would open the project, where they see the instructor.
    const link = dialog.getByRole('link', { name: 'Open to Edit' })
    expect(await link.evaluate((it) => it === document.activeElement)).toBe(false)
    return dialog
  }

  /** @returns whom `where` shows: as having the file open, and at a cursor in it */
  async function seenIn(where: Page | Locator) {
    const here = where.getByRole('list', { name: 'Also in this file' }).getByRole('listitem')
    return {
      here: (await here.allInnerTexts()).sort(),
      cursors: (await where.locator('.cm-ySelectionInfo').allTextContents()).sort(),
    }
  }

  test('students start from its link, and a partner who joins has one project of it', async () => {
    await instructor.goto(`${SCAMPER_URL}/projects.html`)
    await instructor.getByRole('link', { name: 'Labs' }).click()
    await instructor.getByRole('button', { name: 'New Lab…' }).click()
    await instructor.getByRole('dialog').getByRole('textbox').fill('Lab 3')
    await instructor.getByRole('button', { name: 'Next' }).click()
    await instructor.getByRole('combobox').selectOption(starter.id)
    await instructor.getByRole('button', { name: 'Make Lab' }).click()
    await instructor.getByText('Lab 3 is ready.').waitFor()
    const lab = (await listLabs()).find(({ starter: it }) => idOf(it) === starter.id)

    const isInIde = (page: Page) => page.waitForURL('**/index.html?project=*')
    for (const page of [ann, ben]) {
      await page.goto(`${SCAMPER_URL}/projects.html?lab=${lab?.link ?? ''}`)
      await page.getByText(`${names.instructor} can see it as you type`).waitFor()
      await page.getByRole('button', { name: 'Start' }).click()
      await isInIde(page)
      await page.getByRole('button', { name: 'Open lab.scm' }).waitFor()
      await dismiss(page)
    }
    expect((await groupsOf(lab?.id ?? '')).length).toBe(2)

    await ann.getByRole('button', { name: 'Share…' }).click()
    const link = ann.getByRole('group', { name: 'Link to edit' })
    await link.getByRole('button', { name: 'Create link' }).click()
    await ben.goto(await link.getByRole('textbox').inputValue())
    await ben.getByText('Your own copy of Lab 3 had no changes and was removed.').waitFor()

    const tile = await openTiles(lab?.id ?? '')
    await tile.getByText(names.ann).waitFor()
    await tile.getByText(names.ben).waitFor()
    await shows(tile, '; one\n; two')
  })

  test('the instructor sees what they type, and they do not see the instructor', async () => {
    const { lab, project } = await beginTogether()
    for (const page of [ann, ben]) await openLab(page, project)
    const tile = await openTiles(lab)
    await tile.getByText('no edits yet').waitFor()
    await Promise.all([type(ann, 1, ' from Ann'), type(ben, 2, ' from Ben')])
    const both = '; one from Ann\n; two from Ben'
    await shows(tile, both)
    await tile.getByText('just now').waitFor()

    const dialog = await preview(tile)
    await shows(dialog, both)
    const students = [names.ann, names.ben].sort()
    await expect.poll(() => seenIn(dialog)).toEqual({ here: students, cursors: students })
    await type(ben, 1, '!')
    await shows(dialog, '; one from Ann!\n; two from Ben')
    expect(await seenIn(ann)).toEqual({ here: [names.ben], cursors: [names.ben] })
    expect(await seenIn(ben)).toEqual({ here: [names.ann], cursors: [names.ann] })
  })

  test('nothing is noted of an instructor who only looks', async () => {
    const { lab, project } = await beginTogether()
    await openLab(ann, project)
    await type(ann, 1, '!')
    await isSaved(ann)
    const tile = await openTiles(lab)
    const dialog = await preview(tile)
    await type(ann, 1, '?')
    await shows(dialog, '; one!?\n; two')
    await dialog.getByRole('textbox').click()
    await instructor.keyboard.type('x')
    await start(ann)
    // One of the first edit, and one as Ann left, although the instructor still watches.
    await expect.poll(async () => (await versionsOf(project)).length).toBe(2)
    const before = { groups: await groupsOf(lab), versions: await versionsOf(project) }

    await instructor.goto(`${SCAMPER_URL}/labs.html`)
    // The server stores what a page has left, and adds a version if anything was edited.
    await instructor.waitForTimeout(3000)
    expect({ groups: await groupsOf(lab), versions: await versionsOf(project) }).toEqual(before)
  })

  test('an instructor who opens the project is there for all to see', async () => {
    const { lab, project } = await beginTogether()
    for (const page of [ann, ben]) await openLab(page, project)
    await type(ben, 2, ' from Ben')
    await isSaved(ben)
    const tile = await openTiles(lab)
    const dialog = await preview(tile)
    await shows(dialog, '; one\n; two from Ben')
    const lastEdit = async () => (await groupsOf(lab)).map(({ editedAt, place }) => ({ editedAt, place }))
    await expect.poll(async () => (await lastEdit())[0].place).not.toBeNull()
    const before = await lastEdit()

    const opened = instructor.context().waitForEvent('page')
    await dialog.getByRole('link', { name: 'Open to Edit' }).click()
    const helping = await opened
    await shows(helping, '; one\n; two from Ben')
    await dismiss(helping)
    await type(helping, 1, ' with help')
    for (const page of [ann, ben, dialog]) await shows(page, '; one with help\n; two from Ben')
    expect((await seenIn(ann)).here).toEqual([names.ben, names.instructor].sort())
    expect((await seenIn(ann)).cursors).toContain(names.instructor)
    await isSaved(helping)
    expect(await lastEdit()).toEqual(before)

    await type(ann, 1, '!')
    await isSaved(ann)
    for (const page of [ann, ben, helping, instructor]) await page.close()
    await expect.poll(async () => [...new Set((await versionsOf(project)).flat())].sort())
      .toEqual([names.ann, names.ben, names.instructor].sort())
  })
})
