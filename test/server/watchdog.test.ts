// @vitest-environment node

import { spawn } from 'node:child_process'
import { once } from 'node:events'
import { expect, test } from 'vitest'

/** Runs a program that is ended once it is stuck for half a second. */
async function run(program: string) {
  const watched = `
    import { endIfStuck } from './server/src/watchdog.ts'
    endIfStuck(500)
  `
  const child = spawn(
    process.execPath,
    ['--import', 'tsx', '--input-type=module', '-e', watched + program],
    { stdio: ['ignore', 'ignore', 'pipe'] })
  let said = ''
  child.stderr.on('data', (output: Buffer) => { said += output.toString() })
  const [code, signal] = await once(child, 'close') as [number | null, string | null]
  return { code, signal, said }
}

test('a server that is stuck is ended, and one that is not goes on', async () => {
  const [stuck, busy] = await Promise.all([
    run('setTimeout(() => { for (;;); }, 200)'),
    // For longer, but never that long at once.
    run(`const start = Date.now()
      const work = setInterval(() => {
        for (const from = Date.now(); Date.now() - from < 100;);
        if (Date.now() - start > 1500) clearInterval(work)
      }, 10)`),
  ])
  expect(stuck).toEqual({ code: null, signal: 'SIGKILL', said: 'The server is stuck, and ends.\n' })
  expect(busy).toEqual({ code: 0, signal: null, said: '' })
})
