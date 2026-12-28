// Tests on a whole Scamper, most of them in real browsers (see docs/testing.md). Like the
// browser tests they are not part of `npm test`, since they need a server and the browsers.
import { resolve } from 'node:path'
import { defineConfig, type TestProjectConfiguration } from 'vitest/config'

import { testServer } from './test-server'

/** The browsers to run in, for a machine that does not have them all. */
const BROWSERS = (process.env.SCAMPER_BROWSERS ?? 'chromium firefox webkit').split(' ')

/** These need no browser, and so run once. */
const API = 'test/e2e/api.e2e.ts'
const SCRIPTS = 'test/e2e/alone/scripts.e2e.ts'

export default defineConfig(() => {
  const { BETTER_AUTH_URL: url } = testServer()

  /**
   * @param groupOrder those with a higher one wait for the others
   * @param maxWorkers how many files run at once. Each worker has four of the sixteen
   *        students to itself (see `student` in server.ts), so there can be four.
   */
  const project = (
    name: string, include: string, [groupOrder, maxWorkers]: [number, number], browser = '',
  ): TestProjectConfiguration => ({
    test: {
      name,
      include: [include],
      exclude: browser === '' ? [] : [API, SCRIPTS],
      env: { SCAMPER_URL: url, SCAMPER_BROWSER: browser },
      environment: 'node',
      setupFiles: ['test/e2e/setup.ts'],
      testTimeout: 120_000,
      hookTimeout: 120_000,
      // One second is too short for Firefox to make a file on a computer with a slow disk.
      expect: { poll: { timeout: 10_000 } },
      maxWorkers,
      sequence: { groupOrder },
    },
  })

  return {
    root: resolve(import.meta.dirname, '..'),
    test: {
      projects: [
        project('api', API, [0, 4]),
        ...BROWSERS.map((each) => project(each, 'test/e2e/*.e2e.ts', [0, 4], each)),
        // These stop the server, or need everyone else to be gone.
        ...BROWSERS.map((each) => project(`${each} alone`, 'test/e2e/alone/*.e2e.ts', [1, 1], each)),
        project('scripts', SCRIPTS, [2, 1]),
      ],
    },
  }
})
