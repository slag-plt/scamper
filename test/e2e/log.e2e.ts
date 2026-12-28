// Two people have a project together, and an administrator sees in the log what they did
// (#920).

import type { Page } from 'playwright'
import { beforeAll, expect, test } from 'vitest'

import { BROWSER, comeBackTo, signIn } from './scamper'
import {
  ADMINISTRATOR, ask, makeProject, PROJECTS_URL, SCAMPER_URL, shareWith, student,
} from './server'

const OWNER = student(1)
const PARTNER = student(2)
// Which nobody else has, also in another run.
const PROJECT = `Essay <b>${BROWSER}</b> ${Date.now()}`

let administrator: Page
let partner: Page
let id: string

beforeAll(async () => {
  administrator = await signIn(ADMINISTRATOR)
  const owner = await signIn(OWNER)
  partner = await signIn(PARTNER)
  id = await makeProject(owner, PROJECT)
  await shareWith(partner, owner, id, 'view')
})

/** @returns what the log says of the project, the newest first, without the time */
const entries = () =>
  administrator.getByRole('listitem').filter({ hasText: PROJECT }).locator('p').allInnerTexts()

const MADE = `${OWNER} made a link to ${PROJECT}, to view`
const JOINED = `${PARTNER} joined ${PROJECT} of ${OWNER}, to view`
const LEFT = `${PARTNER} left ${PROJECT} of ${OWNER}`

test('has who shared what with whom, for everyone or one of them', async () => {
  await administrator.goto(`${SCAMPER_URL}/admin`)
  await administrator.getByRole('link', { name: 'Log' }).press('Enter')
  await administrator.getByRole('heading', { name: 'Today' }).waitFor()
  const about = administrator.getByRole('combobox', { name: 'About what' })
  await about.selectOption('Sharing')
  await expect.poll(entries).toEqual([JOINED, MADE])
  const signedIn = administrator.getByRole('listitem').filter({ hasText: 'signed in' })
  expect(await signedIn.count()).toBe(0)

  await administrator.getByRole('listitem').filter({ hasText: PROJECT }).first()
    .getByRole('link', { name: PARTNER, exact: true }).click()
  await administrator.getByRole('heading', { name: PARTNER }).waitFor()
  await administrator.getByRole('link', { name: 'Their entries in the log' }).click()
  await expect.poll(entries).toEqual([JOINED])
  // They signed in at the start.
  await signedIn.first().waitFor()

  // Which one has chosen before is still there.
  await administrator.goBack()
  await administrator.goBack()
  await expect.poll(entries).toHaveLength(2)
  expect(await about.inputValue()).toBe('Sharing')
})

test('has the end of it as the administrator comes back to the page', async () => {
  await ask(partner, 'DELETE', `${PROJECTS_URL}/${id}/membership`)
  await comeBackTo(administrator)
  await expect.poll(entries).toEqual([LEFT, JOINED, MADE])
})

test('is not for anyone else', async () => {
  await partner.goto(`${SCAMPER_URL}/admin?page=log`)
  await partner.getByText('This page is only for the administrators').waitFor()
  expect(await partner.getByText(PROJECT).count()).toBe(0)
})
