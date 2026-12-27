// @vitest-environment node

import { describe, expect, test } from 'vitest'

import {
  AccountProblem,
  changeAddress,
  createAccount,
  generatePassword,
  problemsWith,
  resetPassword,
} from '../../server/src/accounts'
import { memoryAuth } from './memory-auth'

describe('generated passwords', () => {
  // These are read aloud, written on paper, and typed by someone who did not
  // choose them, because there is no mail server to send them through.
  const AMBIGUOUS = ['0', 'O', '1', 'l', 'I', '5', 'S', '8', 'B']

  test('is long enough to be worth generating', () => {
    expect(generatePassword()).toHaveLength(16)
  })

  test('avoids characters that are misread when transcribed', () => {
    // Every character of a hundred passwords, so a rare draw is still caught.
    const drawn = new Set(
      Array.from({ length: 100 }, () => generatePassword()).join(''),
    )
    for (const character of AMBIGUOUS) {
      expect([...drawn]).not.toContain(character)
    }
  })

  test('does not repeat itself', () => {
    const passwords = new Set(
      Array.from({ length: 100 }, () => generatePassword()),
    )
    expect(passwords.size).toBe(100)
  })
})

/** @returns the code of the error for signing in as `email`, or undefined if that works */
async function signInError(auth: ReturnType<typeof memoryAuth>['auth'], email: string, password: string) {
  const error: unknown = await auth.api.signInEmail({ body: { email, password } })
    .then(() => undefined, (error: unknown) => error)
  return (error as { body?: { code: string } } | undefined)?.body?.code
}

// Or there would be accounts that nobody can sign in to.
test('an address is good if and only if one can sign in with it', async () => {
  const { auth } = memoryAuth()
  const addresses = [
    'ada@example.edu', 'ada.l+cs@cs.example.edu', "o'brien@example.edu", 'a_b-c@example.edu',
    'ada', 'ada@', '@example.edu', 'ada@example', 'ada@@example.edu', 'ada@example..edu',
    '.ada@example.edu', 'a..da@example.edu', 'ada.@example.edu', "ada'@example.edu",
    'ada lovelace@example.edu', 'zoë@example.edu', 'ada@exämple.edu', 'Ada <ada@example.edu>',
    'ada@example.edu,', 'ada@-example.edu', 'ada@example.e',
  ]
  for (const email of addresses) {
    const [problem] = problemsWith([{ name: 'Ada', email }], [])
    const isRefused = (await signInError(auth, email, 'wrong')) === 'INVALID_EMAIL'
    expect(problem === null, email).toBe(!isRefused)
  }
})

test('an account is made with a good address and name, once', async () => {
  const { auth, tables } = memoryAuth()
  const made = await createAccount(auth, ' Ada@Example.edu', ' Ada ')
  expect(made.email).toBe('ada@example.edu')
  expect(tables.user).toMatchObject([{ email: 'ada@example.edu', name: 'Ada' }])
  for (const [email, name] of [['ADA@example.edu', 'Ada'], ['ada', 'Ada'], ['b@example.edu', ' ']]) {
    await expect(createAccount(auth, email, name)).rejects.toThrow(AccountProblem)
  }
  expect(tables.user).toHaveLength(1)
  expect(await signInError(auth, 'ada@example.edu', made.password)).toBeUndefined()
})

test('an account can have another address, which one signs in with then', async () => {
  const { auth, tables } = memoryAuth()
  const { password } = await createAccount(auth, 'ada@example.edu', 'Ada')
  await createAccount(auth, 'ben@example.edu', 'Ben')
  const id = tables.user[0].id as string
  for (const email of ['ada', '', 'Ben@example.edu']) {
    await expect(changeAddress(auth, id, email)).rejects.toThrow(AccountProblem)
  }
  expect(await signInError(auth, 'ada@example.edu', password)).toBeUndefined()

  const { updatedAt } = tables.user[0]
  expect(await changeAddress(auth, id, 'ADA@example.edu'))
    .toEqual({ email: 'ada@example.edu', before: 'ada@example.edu' })
  expect(tables.user[0].updatedAt).toBe(updatedAt)
  expect(await changeAddress(auth, id, ' Ada.L@Example.edu'))
    .toEqual({ email: 'ada.l@example.edu', before: 'ada@example.edu' })
  expect(await signInError(auth, 'ada.l@example.edu', password)).toBeUndefined()
  expect(await signInError(auth, 'ada@example.edu', password)).toBe('INVALID_EMAIL_OR_PASSWORD')
})

test('an account without a password can be given one', async () => {
  const { auth, tables } = memoryAuth()
  await createAccount(auth, 'ada@example.edu', 'Ada')
  tables.account.length = 0
  const password = await resetPassword(auth, tables.user[0].id as string)
  expect(await signInError(auth, 'ada@example.edu', password)).toBeUndefined()
})
