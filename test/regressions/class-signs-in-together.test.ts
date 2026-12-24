import { expect, test } from 'vitest'

import { createAccount } from '../../server/src/accounts'
import { memoryAuth, ORIGIN } from '../server/memory-auth'

// #861: requests are limited by address, and a class can share one. Three
// sign-ins got through, and page loads were refused after 100, which the IDE
// takes for being signed out.

const EMAIL = 'ada@example.edu'

/** @returns the statuses of `count` requests made at once from one address */
async function statuses(
  auth: ReturnType<typeof memoryAuth>['auth'],
  count: number,
  path: string,
  address: string,
  body?: object,
): Promise<number[]> {
  const responses = await Promise.all(
    Array.from({ length: count }, () =>
      auth.handler(
        new Request(`${ORIGIN}/api/auth${path}`, {
          method: body === undefined ? 'GET' : 'POST',
          headers: {
            'Content-Type': 'application/json',
            Origin: ORIGIN,
            'X-Forwarded-For': address,
          },
          body: body && JSON.stringify(body),
        }),
      ),
    ),
  )
  return responses.map((response) => response.status)
}

test('a class at one address can sign in together', async () => {
  const { auth } = memoryAuth()
  const { password } = await createAccount(auth, EMAIL, 'Ada')
  const signIns = await statuses(auth, 30, '/sign-in/email', '203.0.113.1', {
    email: EMAIL,
    password,
  })
  expect(signIns).toEqual(Array(30).fill(200))
})

test('pages keep loading, however many load from one address', async () => {
  const { auth } = memoryAuth()
  const loads = await statuses(auth, 150, '/get-session', '203.0.113.2')
  expect(loads).toEqual(Array(150).fill(200))
})

test('guessing is still limited, for the address that does it', async () => {
  const { auth } = memoryAuth()
  // No password, so that nothing is hashed and this is quick.
  const guess = (count: number, address: string) =>
    statuses(auth, count, '/sign-in/email', address, { email: EMAIL })

  expect(await guess(100, '203.0.113.3')).toEqual(Array(100).fill(400))
  expect(await guess(1, '203.0.113.3')).toEqual([429])
  expect(await guess(1, '203.0.113.4')).toEqual([400])
})
