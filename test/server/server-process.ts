import { spawn, type ChildProcess } from 'node:child_process'
import { once } from 'node:events'
import { createServer, type AddressInfo } from 'node:net'

import type { ProjectEntry } from '../../src/fs/projects'

/** @returns a port that nothing listens on */
export async function freePort(): Promise<number> {
  const probe = createServer().listen(0)
  await once(probe, 'listening')
  const { port } = probe.address() as AddressInfo
  probe.close()
  await once(probe, 'close')
  return port
}

/** Starts the server as its container does, and waits until it listens. */
export async function startServer(
  port: number,
  env: Record<string, string>,
): Promise<ChildProcess> {
  const server = spawn(process.execPath, ['--import', 'tsx', 'server/src/index.ts'], {
    env: { ...process.env, ...env, PORT: port.toString() },
    stdio: ['ignore', 'pipe', 'pipe'],
  })
  // Which a test can read too.
  server.stderr.pipe(process.stderr, { end: false })
  await new Promise<void>((resolve, reject) => {
    server.stdout.on('data', (output: Buffer) => {
      if (output.includes('listening')) resolve()
    })
    server.on('exit', () => { reject(new Error('The server ended before it listened')) })
  })
  return server
}

/**
 * Asks a started server where the Scratch project of someone is.
 * @param api the address of its API
 * @param headers those that say who asks, on a server with accounts
 */
export async function scratchIn(api: string, headers: Record<string, string> = {}): Promise<string> {
  const { projects } = await (await fetch(`${api}/projects`, { headers })).json() as
    { projects: ProjectEntry[] }
  const scratch = projects.find(({ isScratch }) => isScratch)
  if (scratch === undefined) throw new Error('The server lists no Scratch project')
  return `${api}/projects/${scratch.id}`
}
