// Before each file, the accounts of its students become what they were at first.

import { beforeAll } from 'vitest'

import { clear, personWithoutPage, student } from './server'

beforeAll(async () => {
  await Promise.all(([1, 2, 3, 4] as const).map(async (n) => {
    const person = await personWithoutPage(student(n)).catch((error: unknown) => {
      throw new Error('A run that was stopped may have left the test server like this. ' +
        'Start it anew with: scripts/server/test-server', { cause: error })
    })
    await clear(person)
    await person.request.dispose()
  }))
})
