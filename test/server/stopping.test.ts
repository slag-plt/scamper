// @vitest-environment node

// The server as a process of its own, started as its container starts it, since
// what is tested is what it does with a signal.

import { spawn, type ChildProcess } from 'node:child_process'
import { once } from 'node:events'
import { Agent, request } from 'node:http'
import { createServer, type AddressInfo } from 'node:net'
import { afterEach, beforeEach, expect, test } from 'vitest'
import { WebSocket } from 'ws'

let port: number
let server: ChildProcess

/** @returns a port that nothing listens on */
async function freePort(): Promise<number> {
  const probe = createServer().listen(0)
  await once(probe, 'listening')
  const { port: free } = probe.address() as AddressInfo
  probe.close()
  await once(probe, 'close')
  return free
}

const url = (path: string) => `http://127.0.0.1:${port.toString()}/api/v1/${path}`

beforeEach(async () => {
  port = await freePort()
  server = spawn(process.execPath, ['--import', 'tsx', 'server/src/index.ts'], {
    env: { ...process.env, SCAMPER_STUB: '1', DATABASE_URL: '', PORT: port.toString() },
    stdio: ['ignore', 'pipe', 'inherit'],
  })
  if (server.stdout === null) throw new Error('The server has no output')
  await once(server.stdout, 'data')
})

afterEach(() => {
  server.kill('SIGKILL')
})

test('a server that is stopped ends cleanly', async () => {
  expect((await fetch(url('health'))).status).toBe(200)
  server.kill('SIGTERM')
  expect(await once(server, 'exit')).toEqual([0, null])
})

/**
 * Saves a file over a connection that is kept, as Caddy does, taking a while.
 * @returns whether the server answered
 */
async function slowSave(agent: Agent): Promise<boolean> {
  const save = request(url('fs/files/a.scm'), {
    method: 'PUT',
    agent,
    headers: { 'Content-Type': 'application/octet-stream' },
  })
  save.write('(+ 1 ')
  setTimeout(() => save.end('2)'), 50)
  try {
    const [response] = (await once(save, 'response')) as [NodeJS.ReadableStream]
    response.resume()
    await once(response, 'end')
    return true
  } catch {
    return false
  }
}

test('a server that is stopped does not wait for connections that are kept busy', async () => {
  const clients = [0, 1, 2, 3].map(async () => {
    const agent = new Agent({ keepAlive: true, maxSockets: 1 })
    let saves = 0
    while (await slowSave(agent)) saves++
    agent.destroy()
    return saves
  })
  await new Promise((resolve) => setTimeout(resolve, 300))

  server.kill('SIGTERM')
  expect(await once(server, 'exit')).toEqual([0, null])
  for (const saves of await Promise.all(clients)) expect(saves).toBeGreaterThan(0)
})

test('a server that is stopped tells the pages that are connected', async () => {
  // Without sign-in, only its own pages may connect.
  const page = new WebSocket(url('live').replace('http', 'ws'), { origin: url('') })
  await once(page, 'open')
  server.kill('SIGTERM')
  const [code] = (await once(page, 'close')) as [number]
  expect(code).toBe(1012)
  expect(await once(server, 'exit')).toEqual([0, null])
})

test('a server that is stopped finishes the save it is in the middle of', async () => {
  const save = request(url('fs/files/a.scm'), {
    method: 'PUT',
    headers: { 'Content-Type': 'application/octet-stream', Expect: '100-continue' },
  })
  save.flushHeaders()
  // The server has the request, and waits for the rest of it.
  await once(save, 'continue')
  save.write('(+ 1 ')

  server.kill('SIGTERM')
  // It is stopping once it takes no more requests.
  await expect.poll(() => fetch(url('health')).then(() => true, () => false)).toBe(false)

  save.end('2)')
  const [response] = (await once(save, 'response')) as [{ statusCode: number }]
  expect(response.statusCode).toBe(204)
  expect(await once(server, 'exit')).toEqual([0, null])
})
