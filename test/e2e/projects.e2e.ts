// An account with several projects (#903), of which each page shows one.
//
// See `scamper.ts` for what it needs.

import type { Browser, Page } from 'playwright'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import {
  BROWSERS,
  dismiss,
  openBrowser,
  putFile,
  saveState,
  SCAMPER_URL,
  signIn,
  start,
  storedIn,
  textOf,
  type,
} from './scamper'

const PROJECTS_URL = `${SCAMPER_URL}/api/v1/projects`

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

  const openFile = (filename: string) =>
    page.getByRole('button', { name: `Open ${filename}` }).click()

  const projectShown = () => new URL(page.url()).searchParams.get('project')

  test('a page shows the one in its address, and the next one shows it again', async () => {
    const lab = await make({ names: ['lab.scm'] })
    await start(page, `?project=${lab}`)
    await dismiss(page)
    await openFile('lab.scm')
    await expect.poll(() => textOf(page)).toBe('; in Scratch')
    expect(await page.getByRole('button', { name: 'Open moving.scm' }).count()).toBe(0)
    await type(page, 1, ' no more')
    await expect.poll(() => saveState(page)).toBe('Saved')
    expect(await storedIn(page, 'lab.scm')).toBe('; in Scratch')

    await start(page)
    expect(projectShown()).toBe(lab)
    await openFile('lab.scm')
    await expect.poll(() => textOf(page)).toBe('; in Scratch no more')
  })

  test('a page follows a file to the project that it is moved to', async () => {
    await start(page, `?project=${await scratch()}`)
    await dismiss(page)
    await openFile('moving.scm')
    await expect.poll(() => textOf(page)).toBe('; one')
    await type(page, 1, ' two')
    const lab = await make({ names: [], move: 'moving.scm' })
    await page.getByRole('dialog', { name: 'moving.scm was moved' }).waitFor()
    await page.getByRole('button', { name: 'Open That Project' }).click()
    await expect.poll(projectShown).toBe(lab)
    await page.locator('.loading').waitFor({ state: 'hidden' })
    await openFile('moving.scm')
    await expect.poll(() => textOf(page)).toBe('; one two')
    expect(await storedIn(page, 'moving.scm')).toBeNull()
  })
})
