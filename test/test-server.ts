// The test server, as whatever needs a whole Scamper finds it.

import { execFileSync } from 'node:child_process'
import { readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { parseEnv } from 'node:util'

const root = resolve(import.meta.dirname, '..')

/** @returns the settings of the test server, which has to run, and to be of this checkout */
export function testServer(): NodeJS.Dict<string> {
  const running = execFileSync('docker', [
    'ps', '--quiet', '--filter', 'label=com.docker.compose.project=scamper-test',
    '--filter', `label=com.docker.compose.project.working_dir=${root}`,
    '--filter', 'label=com.docker.compose.service=server',
  ], { encoding: 'utf-8' })
  if (running === '') {
    // Another one has other code than this, which would then not be tested.
    throw new Error('No test server of this checkout runs. Start it with: scripts/server/test-server')
  }
  return parseEnv(readFileSync(resolve(root, '.test-server/.env'), 'utf-8'))
}
