// An account with several projects (#903), of which each page shows one.
//
// See `scamper.ts` for what it needs.

import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  dismiss,
  FILES_URL,
  newComputer,
  openBrowser,
  openFile,
  PROJECTS_URL,
  putFile,
  saveState,
  SCAMPER_URL,
  signIn,
  signInByHand,
  start,
  storedIn,
  textOf,
  type,
} from './scamper'

describe.each(BROWSERS)('projects with %s', (name) => {
  let browser: Browser
  let page: Page
  const made: string[] = []

  beforeAll(async () => {
    browser = await openBrowser(name)
    page = await signIn(browser)
    await putFile(page, 'lab.scm', '; in Scratch')
    await putFile(page, 'moving.scm', '; one')
  })

  afterAll(async () => {
    for (const id of made) await page.request.delete(`${PROJECTS_URL}/${id}`)
    await browser.close()
  })

  async function scratch(): Promise<string> {
    const listed = await page.request.get(PROJECTS_URL)
    const { projects } = (await listed.json()) as {
      projects: { id: string; isScratch: boolean }[]
    }
    return projects.find(({ isScratch }) => isScratch)?.id ?? 'none'
  }

  /** Makes a project from files of Scratch. @returns its id */
  async function make(files: { names: string[]; move?: string }): Promise<string> {
    const response = await page.request.post(PROJECTS_URL, {
      data: { name: 'Lab 3', from: { project: await scratch(), folder: '', ...files } },
    })
    expect(response.status()).toBe(200)
    const { id } = (await response.json()) as { id: string }
    made.push(id)
    return id
  }

  const projectShown = () => new URL(page.url()).searchParams.get('project')

  test('a page shows the one in its address, and the next one shows it again', async () => {
    const lab = await make({ names: ['lab.scm'] })
    await start(page, `?project=${lab}`)
    await dismiss(page)
    await openFile(page, 'lab.scm')
    await expect.poll(() => textOf(page)).toBe('; in Scratch')
    expect(await page.getByRole('button', { name: 'Open moving.scm' }).count()).toBe(0)
    await type(page, 1, ' no more')
    await expect.poll(() => saveState(page)).toBe('Saved')
    expect(await storedIn(page, 'lab.scm')).toBe('; in Scratch')

    await start(page)
    expect(projectShown()).toBe(lab)
    await openFile(page, 'lab.scm')
    await expect.poll(() => textOf(page)).toBe('; in Scratch no more')
  })

  test('a page follows a file to the project that it is moved to', async () => {
    await start(page, `?project=${await scratch()}`)
    await dismiss(page)
    await openFile(page, 'moving.scm')
    await expect.poll(() => textOf(page)).toBe('; one')
    await type(page, 1, ' two')
    const lab = await make({ names: [], move: 'moving.scm' })
    await page.getByRole('dialog', { name: 'moving.scm was moved' }).waitFor()
    await page.getByRole('button', { name: 'Open That Project' }).click()
    await expect.poll(projectShown).toBe(lab)
    await page.locator('.loading').waitFor({ state: 'hidden' })
    await openFile(page, 'moving.scm')
    await expect.poll(() => textOf(page)).toBe('; one two')
    expect(await storedIn(page, 'moving.scm')).toBeNull()
  })

  const nameShown = () => page.getByRole('navigation', { name: 'Project' }).innerText()

  test('one is made, put away and deleted on the page that lists them', async () => {
    await start(page)
    await page.getByRole('link', { name: 'Projects' }).click()
    await makeByHand(page, `Lab of ${name}`)
    await page.locator('.loading').waitFor({ state: 'hidden' })
    expect(await nameShown()).toContain(`Lab of ${name}`)
    expect(await page.getByRole('button', { name: /^Actions for / }).count()).toBe(0)

    await page.getByRole('link', { name: 'Projects' }).click()
    await pick(page, `Lab of ${name}`, 'Archive')
    await page.getByRole('button', { name: 'Show archived' }).click()
    await pick(page, `Lab of ${name}`, 'Delete…')
    await page.getByRole('dialog').getByRole('textbox').fill(`Lab of ${name}`)
    await page.getByRole('button', { name: 'Delete for Good' }).click()
    await page.getByText(`Deleted Lab of ${name}.`).waitFor()
    // It says so before it has listed them again.
    await page.getByRole('link', { name: `Lab of ${name}` }).waitFor({ state: 'detached' })
  })

  test('its address leads to it once one has signed in', async () => {
    const lab = await make({ names: ['lab.scm'] })
    const stranger = await (await newComputer(browser)).newPage()
    await stranger.goto(`${SCAMPER_URL}/?project=${lab}`)
    // WebKit has no files here (see `signIn`), which is said first. Then it asks by itself.
    if (name === 'webkit') await stranger.getByRole('link', { name: 'Sign in' }).click()
    await stranger.getByText('The project that you wanted to open is not here.').waitFor()
    if (name !== 'webkit') {
      await stranger.getByRole('button', { name: 'sign in', exact: true }).click()
    }
    await signInByHand(stranger)
    await stranger.getByRole('button', { name: 'Open lab.scm' }).waitFor()
    expect(new URL(stranger.url()).searchParams.get('project')).toBe(lab)
    await stranger.context().close()
  })

  test.skipIf(name === 'webkit')('those of a browser are left and found again', async () => {
    const alone = await (await newComputer(browser)).newPage()
    await alone.goto(`${SCAMPER_URL}/projects.html`)
    await makeByHand(alone, 'Lab 3')
    await alone.locator('.loading').waitFor({ state: 'hidden' })
    await dismiss(alone)
    await alone.getByRole('button', { name: 'Create file' }).click()
    await alone.getByRole('dialog').getByRole('textbox').fill('lab.scm')
    await alone.keyboard.press('Enter')
    await expect.poll(() => textOf(alone)).toBe('; lab.scm')
    await type(alone, 1, ' and more')
    // At once, so before the file is saved by itself.
    await alone.getByRole('link', { name: 'Projects' }).click()
    // Which only works if the page that was left has let go of them.
    await pick(alone, 'Lab 3', 'Rename…')
    await alone.getByRole('dialog').getByRole('textbox').fill('Lab 4')
    await alone.keyboard.press('Enter')
    await alone.getByRole('link', { name: 'Lab 4' }).click()
    await alone.getByRole('button', { name: 'Open lab.scm' }).click()
    await expect.poll(() => textOf(alone)).toBe('; lab.scm and more')
    await alone.context().close()
  })

  test.skipIf(name === 'webkit')('those of a browser are copied when one signs in', async () => {
    const theirs = `Before of ${name}`
    const visitor = await (await newComputer(browser)).newPage()
    await visitor.goto(`${SCAMPER_URL}/projects.html`)
    await makeByHand(visitor, theirs)
    await visitor.locator('.loading').waitFor({ state: 'hidden' })
    await dismiss(visitor)
    await visitor.getByRole('button', { name: 'Create file' }).click()
    await visitor.getByRole('dialog').getByRole('textbox').fill('main.scm')
    await visitor.keyboard.press('Enter')
    await expect.poll(() => textOf(visitor)).toBe('; main.scm')

    await visitor.getByRole('link', { name: 'Projects' }).click()
    // The page that is left has a button to sign in too.
    await visitor.waitForURL('**/projects.html')
    await visitor.getByRole('button', { name: 'Sign in' }).click()
    await signInByHand(visitor)
    await visitor.getByText(`the project ${theirs} saved in this browser`).waitFor()
    await visitor.getByRole('button', { name: 'Copy', exact: true }).click()
    await visitor.getByText(`Your account has the project ${theirs} now`).waitFor()
    await visitor.keyboard.press('Escape')
    await visitor.getByRole('link', { name: theirs }).click()
    await visitor.getByRole('button', { name: 'Open main.scm' }).waitFor()
    made.push(new URL(visitor.url()).searchParams.get('project') ?? '')

    // The browser still has its own, which the page for a stuck browser shows.
    await visitor.goto(`${SCAMPER_URL}/files.html`)
    await visitor.getByRole('heading', { name: `Project ${theirs}` }).waitFor()
    await visitor.getByRole('button', { name: `Download main.scm in ${theirs}` }).waitFor()
    await visitor.context().close()
  })

  // The only one here that keeps no files in such a context (see `signIn`).
  test.runIf(name === 'webkit')('files that are only in the page are taken along (#915)', async () => {
    const copied = `${FILES_URL}/${encodeURIComponent('lab (from this browser).scm')}`
    // The tests of live editing leave one.
    await page.request.delete(copied)
    const visitor = await (await newComputer(browser)).newPage()
    const asked: string[] = []
    visitor.on('dialog', (dialog) => {
      asked.push(dialog.type())
      void dialog.accept()
    })
    const open = async () => {
      await visitor.goto(SCAMPER_URL)
      await visitor.getByRole('button', { name: 'Work without saving' }).click()
      await visitor.getByText('Your files are only in this page.').waitFor()
      await visitor.locator('.loading').waitFor({ state: 'hidden' })
      await dismiss(visitor)
    }
    const create = async () => {
      await visitor.getByRole('button', { name: 'Create file' }).click()
      await visitor.getByRole('dialog').getByRole('textbox').fill('lab.scm')
      await visitor.keyboard.press('Enter')
      await expect.poll(() => textOf(visitor)).toBe('; lab.scm')
    }
    await open()
    await create()
    await visitor.reload()
    expect(asked).toEqual(['beforeunload'])
    await visitor.getByRole('button', { name: 'Work without saving' }).waitFor()

    await open()
    await create()
    await type(visitor, 1, ' from the page')
    await visitor.getByRole('button', { name: 'Sign in to save your files' }).click()
    await signInByHand(visitor)
    // The account has its own.
    await visitor.getByText('lab.scm -> lab (from this browser).scm').waitFor()
    await visitor.getByRole('button', { name: 'OK' }).click()
    await visitor.getByRole('button', { name: 'Open lab (from this browser).scm' }).waitFor()
    expect(new URL(visitor.url()).searchParams.get('project')).toBe(await scratch())
    expect(asked).toEqual(['beforeunload'])
    expect(await (await visitor.request.get(copied)).text()).toBe('; lab.scm from the page')
    await visitor.request.delete(copied)
    await visitor.context().close()
  })

  test('a file is copied from one to another', async () => {
    const lab = await make({ names: [] })
    await start(page, `?project=${await scratch()}`)
    await dismiss(page)
    await openFile(page, 'lab.scm')
    await expect.poll(() => textOf(page)).toBe('; in Scratch')
    await page.getByRole('button', { name: 'Actions for lab.scm' }).click()
    await page.getByRole('menuitem', { name: 'Copy to Project…' }).click()
    await page.getByRole('combobox').selectOption(lab)
    await page.getByRole('button', { name: 'Copy', exact: true }).click()
    await page.getByRole('button', { name: 'Open That Project' }).click()
    await expect.poll(projectShown).toBe(lab)
    await page.getByRole('button', { name: 'Open lab.scm' }).waitFor()
  })
})

/** Makes the project `name` on the page that lists them, which opens it. */
async function makeByHand(page: Page, name: string): Promise<void> {
  await page.getByRole('button', { name: 'New Project…' }).click()
  await page.getByRole('dialog').getByRole('textbox').fill(name)
  await page.getByRole('button', { name: 'Create' }).click()
  await page.waitForURL(/index\.html\?project=/)
}

/** Picks something in the menu of the project `name` on that page. */
async function pick(page: Page, name: string, label: string): Promise<void> {
  await page.getByRole('button', { name: `Actions for ${name}` }).click()
  await page.getByRole('menuitem', { name: label }).click()
}
