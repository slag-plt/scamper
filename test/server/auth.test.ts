// @vitest-environment node

import { expect, test } from 'vitest'
import { createAccount } from '../../server/src/accounts'
import { memoryAuth, ORIGIN } from './memory-auth'

// Others see it at a cursor and in the history (#903), and would take one person for another.
test('nobody can change their own name', async () => {
  const { auth, tables } = memoryAuth()
  const { email, password } = await createAccount(auth, 'ada@example.edu', 'Ada')
  const { headers } = await auth.api.signInEmail({ body: { email, password }, returnHeaders: true })
  const ask = (path: string, init?: RequestInit) =>
    auth.handler(new Request(`${ORIGIN}/api/auth/${path}`, {
      ...init,
      headers: {
        'content-type': 'application/json',
        origin: ORIGIN,
        cookie: headers.getSetCookie().map((each) => each.split(';')[0]).join('; '),
      },
    }))
  expect(await (await ask('get-session')).json()).toMatchObject({ user: { name: 'Ada' } })
  const { status } = await ask('update-user', {
    method: 'POST',
    body: JSON.stringify({ name: 'Grace' }),
  })
  expect(status).toBe(404)
  expect(tables.user[0].name).toBe('Ada')
})
