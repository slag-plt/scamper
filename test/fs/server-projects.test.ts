import { afterEach, describe, expect, test, vi } from 'vitest'

import { memoryStores } from '../../server/src/store'
import { ServerProjects } from '../../src/fs/server-projects'
import { NotSignedInError } from '../../src/fs/session'
import { ServerUnreachableError } from '../../src/fs/unreachable'
import { answer, BASE_URL } from '../stubs/file-server'
import { testProjects } from './projects-contract'

afterEach(() => { vi.unstubAllGlobals() })

describe('the projects of an account', () => {
  testProjects(() => {
    const stores = memoryStores()
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => answer(stores, input, init))
    return new ServerProjects(BASE_URL)
  })
})

test.each([
  ['a session that has ended', 401, NotSignedInError],
  ['a server that is away', 502, ServerUnreachableError],
])('%s is told apart from other failures', async (_, status, kind) => {
  vi.stubGlobal('fetch', () => Promise.resolve(new Response('{}', { status })))
  await expect(new ServerProjects(BASE_URL).list()).rejects.toThrow(kind)
})
