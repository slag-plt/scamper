// @vitest-environment node

import { expect, test, vi } from 'vitest'
import { createAccount } from '../../server/src/accounts'
import { memoryAuth, ORIGIN } from './memory-auth'

/** Signs in to an account that is new. @returns what that browser can ask from then on */
async function signIn(auth: ReturnType<typeof memoryAuth>['auth']) {
  const { email, password } = await createAccount(auth, 'ada@example.edu', 'Ada')
  const { headers } = await auth.api.signInEmail({ body: { email, password }, returnHeaders: true })
  return (path: string, init?: RequestInit) =>
    auth.handler(new Request(`${ORIGIN}/api/auth/${path}`, {
      ...init,
      headers: {
        'content-type': 'application/json',
        origin: ORIGIN,
        cookie: headers.getSetCookie().map((each) => each.split(';')[0]).join('; '),
      },
    }))
}

// Others see it at a cursor and in the history (#903), and would take one person for another.
test('nobody can change their own name', async () => {
  const { auth, tables } = memoryAuth()
  const ask = await signIn(auth)
  expect(await (await ask('get-session')).json()).toMatchObject({ user: { name: 'Ada' } })
  const { status } = await ask('update-user', {
    method: 'POST',
    body: JSON.stringify({ name: 'Grace' }),
  })
  expect(status).toBe(404)
  expect(tables.user[0].name).toBe('Ada')
})

test('a sign-in is noted, but no other request, nor a wrong password', async () => {
  const noteSignIn = vi.fn(() => Promise.resolve())
  const { auth, tables } = memoryAuth(noteSignIn)
  const ask = await signIn(auth)
  await ask('get-session')
  const { status } = await ask('sign-in/email', {
    method: 'POST',
    body: JSON.stringify({ email: 'ada@example.edu', password: 'wrong' }),
  })
  expect(status).toBe(401)
  expect(noteSignIn.mock.calls).toEqual([[tables.user[0].id]])
})

// BetterAuth would let three through (#920).
test('a class at one address can change their passwords together, and guessing is limited', async () => {
  const { auth } = memoryAuth()
  const change = async (address: string) => {
    const { status } = await auth.handler(new Request(`${ORIGIN}/api/auth/change-password`, {
      method: 'POST',
      headers: { 'content-type': 'application/json', origin: ORIGIN, 'x-forwarded-for': address },
      body: JSON.stringify({ currentPassword: 'a guess', newPassword: 'a new password' }),
    }))
    return status
  }
  // Without a session, so that nothing is hashed and this is quick.
  const tries = await Promise.all(Array.from({ length: 30 }, () => change('203.0.113.1')))
  expect(tries).toEqual(Array(30).fill(401))
  expect(await change('203.0.113.1')).toBe(429)
  expect(await change('203.0.113.2')).toBe(401)
})
