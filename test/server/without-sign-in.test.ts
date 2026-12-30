// @vitest-environment node

// A server without accounts, as `npm run dev:memory` starts it, does whatever it is asked
// to. So only this computer reaches it, and no website that its user visits (#985, #1001).

import type { ChildProcess } from 'node:child_process'
import { once } from 'node:events'
import { request } from 'node:http'
import { connect } from 'node:net'
import { networkInterfaces } from 'node:os'
import { afterAll, beforeAll, expect, test } from 'vitest'
import { WebSocket } from 'ws'

import { freePort, startServer } from './server-process'

let port: number
let server: ChildProcess

beforeAll(async () => {
  port = await freePort()
  server = await startServer(port, { SCAMPER_STUB: '1', DATABASE_URL: '' })
})
afterAll(() => { server.kill('SIGKILL') })

/** @returns the status of the answer, for which `fetch` would not send these headers */
async function ask(method: string, path: string, headers: Record<string, string>) {
  const asked = request({ host: '127.0.0.1', port, method, path, headers })
  asked.end(method === 'POST' ? '{"name":"Lab"}' : undefined)
  const [response] = await once(asked, 'response') as [{ statusCode: number; resume: () => void }]
  response.resume()
  return response.statusCode
}

const at = (host: string) => `${host}:${port}`

/** The addresses at which other computers reach this one. */
const others = Object.values(networkInterfaces()).flat()
  .filter((address) => address?.family === 'IPv4' && !address.internal)
  .filter((address) => address !== undefined)

test.runIf(others.length > 0)('listens to this computer only', async () => {
  for (const { address } of others) {
    const [error] = await once(connect(port, address), 'error') as [NodeJS.ErrnoException]
    expect(error.code).toBe('ECONNREFUSED')
  }
})

test.each(['localhost', '127.0.0.1', '[::1]', '192.168.1.20'])(
  'answers to %s, as a page that it is asked for with', async (name) => {
    const [host, origin] = [at(name), `http://${at(name)}`]
    expect(await ask('GET', '/api/v1/projects', { host })).toBe(200)
    const json = { 'content-type': 'application/json' }
    expect(await ask('POST', '/api/v1/projects', { ...json, host, origin })).toBe(200)
  })

test.each(['evil.example', 'localhost.evil.example', '127.0.0.1.evil.example'])(
  'does not answer to %s, which can lead to this computer', async (name) => {
    const [host, origin] = [at(name), `http://${at(name)}`]
    for (const path of ['/api/v1/projects', '/api/v1/health', '/api/auth/methods']) {
      expect(await ask('GET', path, { host })).toBe(403)
    }
    expect(await ask('POST', '/api/v1/projects', { host, origin })).toBe(403)

    const page = new WebSocket(
      `ws://127.0.0.1:${port}/api/v1/live`, { headers: { host }, origin })
    const [error] = await once(page, 'error') as [Error]
    expect(error.message).toContain('403')
  })

test('takes no change from a page of another site, or of another server here', async () => {
  const host = at('localhost')
  for (const origin of ['http://evil.example', 'http://localhost:1', 'null']) {
    expect(await ask('POST', '/api/v1/projects', { host, origin })).toBe(403)
  }
})

// A browser says that much with whatever has no origin.
test.each([
  ['cross-site', 403],
  ['same-site', 403],
  ['same-origin', 200],
  ['none', 200],
])('answers to a request that is %s with %i', async (site, status) => {
  const headers = { host: at('localhost'), 'sec-fetch-site': site }
  expect(await ask('GET', '/api/v1/projects', headers)).toBe(status)
})
