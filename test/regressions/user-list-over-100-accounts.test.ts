import { expect, test } from 'vitest'

import { listAccounts } from '../../server/src/accounts'
import { memoryAuth } from '../server/memory-auth'

// #862: BetterAuth returns at most 100 accounts unless it is told otherwise.
test('every account is listed, oldest first', async () => {
  const { auth, tables } = memoryAuth()
  const emails = Array.from({ length: 152 }, (_, i) => `s${i.toString()}@example.edu`)
  emails.forEach((email, i) => {
    const createdAt = new Date(2026, 0, 1, 0, i)
    // The newest first, so that the order is not the one they are kept in.
    tables.user.unshift({ id: email, email, name: email, createdAt })
  })

  const listed = await listAccounts(auth)
  expect(listed.map((account) => account.email)).toEqual(emails)
})

test('a server without accounts lists none', async () => {
  expect(await listAccounts(memoryAuth().auth)).toEqual([])
})
