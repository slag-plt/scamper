import { expect, test } from 'vitest'

import { addressesOf, isQuiet, peopleOf, summaryOf } from '../../../src/app/labs/quiet'
import type { Group } from '../../../src/fs/labs'

const NOW = new Date('2026-09-01T10:00:00Z')
const ago = (minutes: number) => new Date(NOW.getTime() - minutes * 60_000).toISOString()

/** @returns a group that started an hour ago, or `started` minutes ago */
const group = (names: string, edited: number | null, started = 60): Group => ({
  id: names,
  people: names.split(' ').map((name) => {
    const id = name.toLowerCase()
    return { id, name, email: `${id}@example.edu` }
  }),
  startedAt: ago(started),
  editedAt: edited === null ? null : ago(edited),
  file: null,
  doc: null,
  place: null,
})

test('a group is quiet after five minutes without an edit, or since it has started', () => {
  expect(isQuiet(group('Ada', 5), NOW)).toBe(true)
  expect(isQuiet(group('Ada', 4.9), NOW)).toBe(false)
  expect(isQuiet(group('Ada', null, 5), NOW)).toBe(true)
  expect(isQuiet(group('Ada', null, 4.9), NOW)).toBe(false)
})

test('people are named as in a sentence', () => {
  expect(['Ada', 'Ada Ben', 'Ada Ben Cleo'].map((names) => peopleOf(group(names, 0))))
    .toEqual(['Ada', 'Ada and Ben', 'Ada, Ben, and Cleo'])
  expect(addressesOf(group('Ada Ben', 0)))
    .toBe('Ada (ada@example.edu) and Ben (ben@example.edu)')
})

test('the summary names the groups that may need a look', () => {
  const busy = group('Ada Ben', 1)
  expect(summaryOf([busy], NOW)).toBe('')
  expect(summaryOf([busy, group('Cleo', 6), group('Dan Eve', 20), group('Finn', null)], NOW))
    .toBe('No edits in the last 5 minutes: Cleo; Dan and Eve. No edits yet: Finn.')
})

test('it leaves out who has just started', () => {
  expect(summaryOf([group('Ada', null, 4.9), group('Ben', null, 1)], NOW)).toBe('')
  expect(summaryOf([group('Ada', null, 4.9), group('Ben', null, 5)], NOW)).toBe('No edits yet: Ben.')
})

test('it does not name everyone', () => {
  const quiet = [group('Ada', 6), group('Ben', 7)]
  expect(summaryOf(quiet, NOW)).toBe('No edits in the last 5 minutes.')
  expect(summaryOf([...quiet, group('Cleo', null)], NOW))
    .toBe('No edits in the last 5 minutes. No edits yet: Cleo.')
  expect(summaryOf([group('Ada', null), group('Ben', null)], NOW)).toBe('No edits yet.')
  // One says who it is.
  expect(summaryOf([group('Ada', null)], NOW)).toBe('No edits yet: Ada.')
})
