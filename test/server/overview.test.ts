// @vitest-environment node

// That the overview (#920) hears from the live channel who is here, which only the server as
// a whole connects. What else it says is tested in admin-routes.test.ts.

import type { ChildProcess } from 'node:child_process'
import { afterAll, beforeAll, expect, test } from 'vitest'

import type { Overview } from '../../src/fs/admin'
import { connectPage } from './live-page'
import { freePort, scratchIn, startServer } from './server-process'

let port: number
let server: ChildProcess

beforeAll(async () => {
  port = await freePort()
  server = await startServer(port, { SCAMPER_STUB: '1', DATABASE_URL: '' })
})
afterAll(() => { server.kill('SIGKILL') })

test('the overview counts who has a file open', async () => {
  const origin = `http://127.0.0.1:${port}`
  const people = async () => {
    const response = await fetch(`${origin}/api/v1/admin/overview`)
    return (await response.json() as Overview).people
  }
  const scratch = await scratchIn(`${origin}/api/v1`)
  await fetch(`${scratch}/fs/files/a.scm`, {
    method: 'PUT', headers: { 'Content-Type': 'application/octet-stream' }, body: '(+ 1 2)',
  })
  const opened = await fetch(`${scratch}/documents`, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ name: 'a.scm' }),
  })
  const { docId } = await opened.json() as { docId: string }
  expect(await people()).toBe(0)

  const page = connectPage(docId, port, { origin }, `?project=${scratch.split('/').at(-1)}`)
  await expect.poll(people).toBe(1)
  page.provider.destroy()
  await expect.poll(people).toBe(0)
})
