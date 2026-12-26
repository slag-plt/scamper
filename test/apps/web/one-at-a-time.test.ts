import { expect, test } from 'vitest'
import { oneAtATime } from '../../../src/app/web/turns'

test('runs once more for all who call it while it runs', async () => {
  let runs = 0
  let isRunning = false
  const list = oneAtATime(async () => {
    expect(isRunning).toBe(false)
    isRunning = true
    runs++
    await Promise.resolve()
    isRunning = false
  })
  const first = list()
  const [second, third] = [list(), list()]
  await first
  expect(runs).toBe(1)
  await Promise.all([second, third])
  expect(runs).toBe(2)
  await list()
  expect(runs).toBe(3)
})

test('nobody gets in between one run and the next', async () => {
  let running = 0
  let most = 0
  const list = oneAtATime(async () => {
    most = Math.max(most, ++running)
    await new Promise((resolve) => setTimeout(resolve, 1))
    running--
  })
  const first = list()
  const second = list()
  await first
  await Promise.all([list(), second])
  expect(most).toBe(1)
})

test('runs again after it has failed', async () => {
  const fail = [true, false]
  const action = oneAtATime(() => fail.shift() ? Promise.reject(new Error('away')) : Promise.resolve())
  const first = action()
  const second = action()
  await expect(first).rejects.toThrow('away')
  await second
})
