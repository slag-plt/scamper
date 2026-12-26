// Real browsers against a Scamper that runs somewhere: the whole stack, as deployed
// (see docs/testing.md). Like the browser tests it is not part of `npm test`, since it
// needs both.
import { resolve } from 'path'
import { defineConfig } from 'vitest/config'

export default defineConfig({
  root: resolve(import.meta.dirname, '..'),
  test: {
    include: ['test/e2e/**/*.e2e.ts'],
    environment: 'node',
    testTimeout: 120_000,
    hookTimeout: 120_000,
    // One second is too short for Firefox to make a file on a computer with a slow disk.
    expect: { poll: { timeout: 10_000 } },
    // They stop and start the one server that they all use.
    fileParallelism: false,
  },
})
