// @vitest-environment node

// Whatever is in someone's files, going to their address never has the browser show them as
// a page of this site (#920).

import type { ChildProcess } from 'node:child_process'
import { afterAll, beforeAll, expect, test } from 'vitest'

import { freePort, scratchIn, startServer } from './server-process'

let server: ChildProcess
let api: string

beforeAll(async () => {
  const port = await freePort()
  server = await startServer(port, { SCAMPER_STUB: '1', DATABASE_URL: '' })
  api = `http://127.0.0.1:${port}/api/v1`
})
afterAll(() => { server.kill('SIGKILL') })

test('a file is a download, and never a page', async () => {
  const PAGE = '<script>alert(document.cookie)</script>'
  const scratch = await scratchIn(api)
  const saved = await fetch(`${scratch}/fs/files/page.html`, {
    method: 'PUT', headers: { 'Content-Type': 'application/octet-stream' }, body: PAGE,
  })
  expect(saved.ok).toBe(true)
  const { accounts } = await (await fetch(`${api}/admin/accounts`)).json() as
    { accounts: { id: string }[] }
  const root = `${api}/admin/accounts/${accounts[0].id}/projects`
  const { projects } = await (await fetch(root)).json() as { projects: { id: string }[] }
  for (const address of [
    `${scratch}/fs/files/page.html`,
    `${root}/${projects[0].id}/fs/files/page.html`,
  ]) {
    const response = await fetch(address)
    expect(await response.text()).toBe(PAGE)
    expect(Object.fromEntries(response.headers)).toMatchObject({
      'content-type': 'application/octet-stream',
      'content-disposition': 'attachment',
      'x-content-type-options': 'nosniff',
      'cache-control': 'no-store',
    })
  }
})
