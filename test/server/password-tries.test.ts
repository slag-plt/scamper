// @vitest-environment node

import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'

import { PasswordTries } from '../../server/src/password-tries'

const MINUTE = 60_000

let tries: PasswordTries

beforeEach(() => {
  vi.useFakeTimers({ toFake: ['performance'] })
  tries = new PasswordTries()
})

afterEach(() => { vi.useRealTimers() })

/** Types a wrong password. @returns what stands in the way of that, if anything */
function type(who = 'ada'): string | undefined {
  try {
    tries.begin(who)
    tries.wasWrong(who)
    return undefined
  } catch (error) {
    return (error as Error).message
  }
}

const typeTimes = (count: number, who?: string) => Array.from({ length: count }, () => type(who))

describe('wrong passwords (#990)', () => {
  test('are no reason to wait until there are ten in a row', () => {
    expect(typeTimes(10)).toEqual(Array(10).fill(undefined))
    expect(type()).toBe('Too many wrong passwords. Try again in a second.')
    expect(type('ben')).toBeUndefined()
  })

  test('take twice as long after each, but never more than a minute', () => {
    typeTimes(10)
    for (const seconds of [1, 2, 4, 8, 16, 32, 60, 60, 60]) {
      vi.advanceTimersByTime(seconds * 1000 - 1)
      expect(type(), `${seconds} s`).toBe('Too many wrong passwords. Try again in a second.')
      vi.advanceTimersByTime(1)
      expect(type(), `${seconds} s`).toBeUndefined()
    }
    expect(type()).toBe('Too many wrong passwords. Try again in 60 seconds.')
  })

  test('are not more for asking while one has to wait', () => {
    typeTimes(1000)
    vi.advanceTimersByTime(1000)
    expect(type()).toBeUndefined()
  })

  test('count before they are found to be wrong', () => {
    for (let i = 0; i < 10; i++) tries.begin('ada')
    expect(() => { tries.begin('ada') }).toThrow('Too many')
    // Each is told apart when it is.
    expect([tries.wasWrong('ada'), tries.wasWrong('ada')]).toEqual([1, 2])
  })

  test('are forgotten with the right one', () => {
    typeTimes(9)
    tries.begin('ada')
    tries.wasRight('ada')
    expect(typeTimes(10)).toEqual(Array(10).fill(undefined))
    expect(type()).toBeDefined()
  })

  test('are forgotten ten minutes after the last', () => {
    typeTimes(10)
    vi.advanceTimersByTime(10 * MINUTE - 1)
    typeTimes(1)
    expect(type()).toBe('Too many wrong passwords. Try again in 2 seconds.')
    vi.advanceTimersByTime(10 * MINUTE)
    expect(typeTimes(10)).toEqual(Array(10).fill(undefined))
  })

  test('are remembered of ten thousand at once, whoever tried last', () => {
    typeTimes(10)
    for (let i = 1; i < 10_000; i++) type(`other ${i}`)
    expect(type()).toBeDefined()
    type('one more')
    expect(type()).toBeUndefined()
  })
})
