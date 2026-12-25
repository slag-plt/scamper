import { afterEach, expect, test, vi } from 'vitest'

import { LiveFiles } from '../../../src/app/web/live-files'
import { Turns } from '../../../src/app/web/turns'
import { serverBackend } from '../../../src/fs'
import { LiveServer } from '../../stubs/live-server'

// As after a new release, which does not have the files of the one before.
vi.mock('../../../src/app/web/live-document', () => {
  throw new Error('Failed to fetch dynamically imported module')
})

afterEach(() => { vi.unstubAllGlobals() })

test('a file is saved as a whole if the code to edit it live cannot be loaded', async () => {
  const server = await LiveServer.start()
  await server.put('lab.scm', 'one')
  const live = new LiveFiles(server.url, serverBackend(server.url), () => undefined)
  expect(await live.open('lab.scm', new Turns(), {})).toBe('off')
  await server.stop()
})
