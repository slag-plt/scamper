import { expect, test } from 'vitest'

import { clockOf, daysOf } from '../../../src/app/web/days'

const at = (...parts: [number, number, number, number, number]) => new Date(...parts).toISOString()

test('puts times under their days, in the order that they have', () => {
  const now = new Date(2026, 7, 7, 14, 4)
  const times = [
    at(2026, 7, 7, 0, 0), at(2026, 7, 6, 23, 59), at(2026, 7, 6, 8, 0), at(2025, 7, 7, 8, 0),
  ]
  expect(daysOf(times, now)).toEqual([
    { name: 'Today', indices: [0] },
    { name: 'Aug 6', indices: [1, 2] },
    { name: 'Aug 7 2025', indices: [3] },
  ])
  expect(daysOf([], now)).toEqual([])
})

test('leaves the day out of a time, whichever it is', () => {
  expect(clockOf(at(2025, 7, 7, 14, 4))).toBe('2:04pm')
})
