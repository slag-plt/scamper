// One student at two computers, with the same file open on both (#902).

import type { Page } from 'playwright'
import { beforeAll, beforeEach, expect, test } from 'vitest'

import {
  allSaved, isSaved, openFile, shows, signIn, startWith, textOf, type,
} from './scamper'
import { ask, putFile, SCAMPER_URL, student } from './server'

const STUDENT = student(1)
const TEXT = '; one\n; two\n; three'

let here: Page
let there: Page

beforeAll(async () => {
  here = await signIn(STUDENT)
  there = await signIn(STUDENT)
})

beforeEach(async () => {
  await putFile(here, 'lab.scm', TEXT)
  await putFile(here, 'other.scm', '')
  await Promise.all([here, there].map((page) => startWith(page, 'lab.scm', TEXT)))
})

test('both type at once, and both have everything', async () => {
  await Promise.all([type(here, 1, ' typed here'), type(there, 3, ' typed there')])
  await allSaved([here, there], 'lab.scm', '; one typed here\n; two\n; three typed there')

  // Undoing takes back what was typed here, and not what was typed there.
  await here.keyboard.press('ControlOrMeta+z')
  await allSaved([here, there], 'lab.scm', '; one\n; two\n; three typed there')
})

test('an edit made just before opening another file is saved', async () => {
  await type(here, 2, ' quick')
  await openFile(here, 'other.scm')
  await shows(here, '')
  await openFile(here, 'lab.scm')
  await allSaved([here, there], 'lab.scm', '; one\n; two quick\n; three')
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
  await isSaved(here)
  expect(await textOf(here)).toBe(`; one${letters}\n; two\n; three`)
  await there.request.delete(`${SCAMPER_URL}/api/v1/fs/files/moved%2Flab.scm`)
})

test('two tabs of one browser are like two computers, except for who is signed in', async () => {
  const tab = await here.context().newPage()
  await startWith(tab, 'lab.scm', TEXT)
  await Promise.all([type(here, 1, ' here'), type(tab, 3, ' in the tab')])
  await allSaved([here, there, tab], 'lab.scm', '; one here\n; two\n; three in the tab')
  expect(await tab.locator('dialog[open]').count()).toBe(0)

  await ask(here, 'POST', `${SCAMPER_URL}/api/auth/sign-out`, {})
  await here.evaluate(() => { localStorage.setItem('scamper-account-changed', 'now') })
  // Or it says that it cannot keep files in the browser, see `newComputer`.
  await tab.getByRole('button', { name: 'Sign in', exact: true })
    .or(tab.getByText('Scamper cannot keep files in this browser')).waitFor()
  await here.context().close()
  here = await signIn(STUDENT)
})
