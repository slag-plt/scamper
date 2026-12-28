// One student at two computers, of which one is on a network that can block WebSockets (#902).

import type { Page, WebSocketRoute } from 'playwright'
import { beforeAll, beforeEach, expect, test } from 'vitest'

import {
  allSaved, comeBackTo, dismiss, isSaved, saveState, shows, signIn, startWith, textOf, type,
} from './scamper'
import { FILES_URL, putFile, storedIn, student } from './server'

const STUDENT = student(1)
const TEXT = '; one\n; two\n; three'
const COPY = 'lab (from this browser).scm'

/** What the file drawer says on a network that lets no WebSocket through. */
const CUT_OFF = /^This network lets no live connection through/

let there: Page
let here: Page
/** Says whether the network here blocks WebSockets, from now on. */
let block: (isBlocked: boolean) => void

beforeAll(async () => { there = await signIn(STUDENT) })

beforeEach(async () => {
  here = await signIn(STUDENT)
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
  block = (isNow) => {
    isBlocked = isNow
    if (isBlocked) for (const each of open) void each.close()
    open.clear()
  }

  await there.request.delete(`${FILES_URL}/${encodeURIComponent(COPY)}`)
  await putFile(there, 'lab.scm', TEXT)
  await startWith(there, 'lab.scm', TEXT)
  return () => here.context().close()
})

test('without WebSockets a file is only to look at, until they get through', async () => {
  block(true)
  await startWith(here, 'lab.scm', TEXT)
  await here.getByText(CUT_OFF).waitFor()
  const text = here.locator('.cm-content').first()
  expect(await text.getAttribute('aria-readonly')).toBe('true')
  await type(here, 1, ' lost')
  expect(await textOf(here)).toBe(TEXT)
  // It shows what others have saved, like any page that one comes back to.
  await type(there, 3, ' typed there')
  await isSaved(there)
  await comeBackTo(here)
  await shows(here, '; one\n; two\n; three typed there')

  block(false)
  await here.getByText(CUT_OFF).waitFor({ state: 'hidden' })
  await expect.poll(() => text.getAttribute('aria-readonly')).toBeNull()
  await type(here, 1, ' typed here')
  await allSaved([here, there], 'lab.scm', '; one typed here\n; two\n; three typed there')
})

test('WebSockets are blocked while both type, and nothing is lost', async () => {
  await startWith(here, 'lab.scm', TEXT)
  await type(here, 1, ' before')
  await allSaved([here, there], 'lab.scm', '; one before\n; two\n; three')
  block(true)
  await type(here, 1, ' and after')
  await here.getByText(CUT_OFF).waitFor()
  expect(await saveState(here)).toBe('Not saved yet')
  await type(here, 1, ' that')
  await type(there, 3, ' after')
  block(false)
  await allSaved(
    [here, there], 'lab.scm', '; one before and after that\n; two\n; three after')
})

test.each([
  ['deleted', null, 'Your changes are saved', 'lab.scm'],
  ['replaced', '; new', 'Changed in two places', COPY],
])('what was typed meanwhile is saved if the file was %s', async (how, by, title, place) => {
  await startWith(here, 'lab.scm', TEXT)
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
