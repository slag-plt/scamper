// The server is killed while a student types at two computers, and started again (#902).

import { execFileSync } from 'node:child_process'
import type { Page } from 'playwright'
import { beforeAll, beforeEach, expect, test } from 'vitest'

import {
  allSaved, dismiss, openFile, saveState, signIn, start, startWith, type,
} from '../scamper'
import { putFile, removeFiles, SCAMPER_URL, script, storedIn, student } from '../server'

const STUDENT = student(1)
const TEXT = '; one\n; two\n; three'
const COPY = 'lab (from this browser).scm'

/** Does something with the container of the API, and nothing with the others. */
const docker = (command: 'kill' | 'start') =>
  execFileSync('docker', [command, 'scamper-test-server-1'], { stdio: 'pipe' })

let here: Page
let there: Page

beforeAll(async () => {
  here = await signIn(STUDENT)
  there = await signIn(STUDENT)
})

beforeEach(async () => {
  await removeFiles(here, COPY)
  await putFile(here, 'lab.scm', TEXT)
  await Promise.all([here, there].map((page) => startWith(page, 'lab.scm', TEXT)))
})

/** Starts the server, and waits until it answers. */
async function startServer() {
  docker('start')
  await expect.poll(async () => {
    const answer = await here.context().request.get(`${SCAMPER_URL}/api/v1/health`)
      .catch(() => undefined)
    return answer?.ok()
  }, { timeout: 60_000 }).toBe(true)
}

/** Types here while the server is down, and closes the page for a new one. */
async function typeAndLeave(text: string) {
  docker('kill')
  await type(here, 1, text)
  await expect.poll(() => saveState(here)).toBe('Not saved yet')
  await expect.poll(() => here.evaluate(() => JSON.stringify(localStorage))).toContain(text)
  const context = here.context()
  await here.close()
  here = await context.newPage()
  await startServer()
}

/**
 * Opens lab.scm here, again if the page says that it is offline: Chromium can drop the
 * request while the network of the server's container comes up (see `start`).
 */
async function openHere() {
  const opened = here.locator('.file.selected')
  const offline = here.getByRole('dialog', { name: 'Scamper is offline' })
  for (;;) {
    await openFile(here, 'lab.scm')
    await opened.or(offline).first().waitFor()
    if (await opened.isVisible()) return
    await dismiss(here)
    await here.locator('.status-dot.online').waitFor()
  }
}

test('nothing is lost that both type meanwhile', async () => {
  await Promise.all([type(here, 1, ' before'), type(there, 3, ' before')])
  docker('kill')
  await type(here, 1, ' and after')
  await type(there, 2, ' after')
  await expect.poll(() => saveState(here)).toBe('Not saved yet')
  await startServer()
  await allSaved(
    [here, there], 'lab.scm', '; one before and after\n; two after\n; three before')
  // The file and its document are the same, also for the script that looks for others.
  await script('doc-check')
})

test('edits are saved that a page could not send before it was closed', async () => {
  await typeAndLeave(' kept')
  await start(here, '', 'Your changes are saved')
  await dismiss(here)
  await openHere()
  await allSaved([here, there], 'lab.scm', '; one kept\n; two\n; three')
})

test('they go to a copy if the file was changed meanwhile', async () => {
  await typeAndLeave(' kept')
  await type(there, 3, ' typed there')
  const others = '; one\n; two\n; three typed there'
  await expect.poll(() => storedIn(there, 'lab.scm'), { timeout: 60_000 }).toBe(others)
  await start(here, '', 'Changed in two places')
  expect(await storedIn(there, COPY)).toBe('; one kept\n; two\n; three')
  expect(await storedIn(there, 'lab.scm')).toBe(others)
})
