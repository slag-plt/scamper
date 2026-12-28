// An account with several projects (#903), of which each page shows one.

import type { Page } from 'playwright'
import { beforeAll, expect, test } from 'vitest'

import {
  BROWSER, createProject, isLoaded, isSaved, newComputer, openFile, pickFor,
  projectShown, shows, signIn, signInByHand, start, startWith, type,
} from './scamper'
import { ask, PROJECTS_URL, putFile, SCAMPER_URL, scratchOf, storedIn, student } from './server'

const STUDENT = student(1)

let page: Page
let scratch: string

beforeAll(async () => {
  page = await signIn(STUDENT)
  scratch = await scratchOf(page)
  await putFile(page, 'lab.scm', '; in Scratch')
  await putFile(page, 'moving.scm', '; one')
})

/** Makes a project from files of Scratch. @returns its id */
const make = async (files: { names: string[]; move?: string }): Promise<string> =>
  (await ask<{ id: string }>(page, 'POST', PROJECTS_URL, {
    name: 'Lab 3', from: { project: scratch, folder: '', ...files },
  })).id

test('a page shows the one in its address, and the next one shows it again', async () => {
  const lab = await make({ names: ['lab.scm'] })
  await startWith(page, 'lab.scm', '; in Scratch', `?project=${lab}`)
  expect(await page.getByRole('button', { name: 'Open moving.scm' }).count()).toBe(0)
  await type(page, 1, ' no more')
  await isSaved(page)
  expect(await storedIn(page, 'lab.scm')).toBe('; in Scratch')

  await start(page)
  expect(projectShown(page)).toBe(lab)
  await openFile(page, 'lab.scm')
  await shows(page, '; in Scratch no more')
})

test('a page follows a file to the project that it is moved to', async () => {
  await startWith(page, 'moving.scm', '; one', `?project=${scratch}`)
  await type(page, 1, ' two')
  const lab = await make({ names: [], move: 'moving.scm' })
  await page.getByRole('dialog', { name: 'moving.scm was moved' }).waitFor()
  await page.getByRole('button', { name: 'Open That Project' }).click()
  await expect.poll(() => projectShown(page)).toBe(lab)
  await isLoaded(page)
  await openFile(page, 'moving.scm')
  await shows(page, '; one two')
  expect(await storedIn(page, 'moving.scm')).toBeNull()
})

test('a file is copied from one to another', async () => {
  const lab = await make({ names: [] })
  await startWith(page, 'lab.scm', '; in Scratch', `?project=${scratch}`)
  await page.getByRole('button', { name: 'Actions for lab.scm' }).click()
  await page.getByRole('menuitem', { name: 'Copy to Project…' }).click()
  await page.getByRole('combobox').selectOption(lab)
  await page.getByRole('button', { name: 'Copy', exact: true }).click()
  await page.getByRole('button', { name: 'Open That Project' }).click()
  await expect.poll(() => projectShown(page)).toBe(lab)
  await page.getByRole('button', { name: 'Open lab.scm' }).waitFor()
})

test('one is made, put away and deleted on the page that lists them', async () => {
  await start(page)
  await page.getByRole('link', { name: 'Projects' }).click()
  await createProject(page, 'Essay')
  await isLoaded(page)
  expect(await page.getByRole('navigation', { name: 'Project' }).innerText()).toContain('Essay')
  expect(await page.getByRole('button', { name: /^Actions for / }).count()).toBe(0)

  await page.getByRole('link', { name: 'Projects' }).click()
  await pickFor(page, 'Essay', 'Archive')
  await page.getByRole('button', { name: 'Show archived' }).click()
  await pickFor(page, 'Essay', 'Delete…')
  await page.getByRole('dialog').getByRole('textbox').fill('Essay')
  await page.getByRole('button', { name: 'Delete for Good' }).click()
  await page.getByText('Deleted Essay.').waitFor()
  // It says so before it has listed them again.
  await page.getByRole('link', { name: 'Essay' }).waitFor({ state: 'detached' })
})

test('its address leads to it once one has signed in', async () => {
  const lab = await make({ names: ['lab.scm'] })
  const stranger = await (await newComputer()).newPage()
  await stranger.goto(`${SCAMPER_URL}/?project=${lab}`)
  // WebKit has no files here (see `newComputer`), which is said first. Then it asks by itself.
  if (BROWSER === 'webkit') await stranger.getByRole('link', { name: 'Sign in' }).click()
  await stranger.getByText('The project that you wanted to open is not here.').waitFor()
  if (BROWSER !== 'webkit') {
    await stranger.getByRole('button', { name: 'sign in', exact: true }).click()
  }
  await signInByHand(stranger, STUDENT)
  await stranger.getByRole('button', { name: 'Open lab.scm' }).waitFor()
  expect(projectShown(stranger)).toBe(lab)
  await stranger.context().close()
})
