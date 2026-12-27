import { describe, expect, test } from 'vitest'

import { listed } from '../../../src/app/projects/project-list'
import { howLongAgo } from '../../../src/app/shared/how-long-ago'
import { inWords, whoCanSee, whoHas } from '../../../src/app/web/in-words'
import { MAX_NAME_LENGTH, problemWithProjectName } from '../../../src/app/web/project-name'
import type { ProjectEntry } from '../../../src/fs/projects'
import { ServerProjects } from '../../../src/fs/server-projects'
import { BASE_URL } from '../../stubs/file-server'
import { Site } from '../../stubs/site'

const entry = (changes: Partial<ProjectEntry>): ProjectEntry => ({
  id: changes.name ?? 'id', name: 'lab', owner: 'Ada', role: 'owner', others: [],
  isScratch: false, isArchived: false, changedAt: '2026-01-05T10:00:00.000Z', ...changes,
})

describe('the list', () => {
  const projects = [
    entry({ name: 'Lab 3' }),
    entry({ name: 'Old lab', isArchived: true }),
    entry({ name: 'Scratch', isScratch: true }),
    entry({ name: 'Homework' }),
  ]
  const names = (search: string) => {
    const { shown, archived } = listed(projects, search)
    return [shown.map(({ name }) => name), archived.map(({ name }) => name)]
  }

  test('begins with Scratch, keeps the order of the rest, and has the archived ones apart', () => {
    expect(names('')).toEqual([['Scratch', 'Lab 3', 'Homework'], ['Old lab']])
  })

  test('has those with the search in their name, however it is written', () => {
    expect(names(' LAB ')).toEqual([['Lab 3'], ['Old lab']])
    expect(names('nothing')).toEqual([[], []])
  })
})

test.each<[string, Partial<ProjectEntry>]>([
  ['only you', {}],
  ['with Ben', { others: ['Ben'] }],
  ['with Ben and Cleo', { others: ['Ben', 'Cleo'] }],
  ['from Cleo', { role: 'edit', owner: 'Cleo', others: ['Cleo'] }],
  ['from Cleo, with Ben', { role: 'edit', owner: 'Cleo', others: ['Cleo', 'Ben'] }],
  ['from Cleo, view only', { role: 'view', owner: 'Cleo', others: ['Cleo'] }],
])('a project says who has it: %s', (expected, changes) => {
  expect(whoHas(entry(changes))).toBe(expected)
})

test.each<[string, string, Partial<ProjectEntry>]>([
  ['Lab 3, seen by Hart', 'Hart can see this', {}],
  ['with Ben · Lab 3, seen by Hart', 'with Ben · Hart can see this', { others: ['Ben'] }],
  [
    'from Cleo, view only · Lab 3, seen by Hart', 'from Cleo, view only · Hart can see this',
    { role: 'view', owner: 'Cleo', others: ['Cleo'] },
  ],
  [
    'from Cleo, with Ben · Lab 3, seen by Hart', 'from Cleo, with Ben · Hart can see this',
    { role: 'edit', owner: 'Cleo', others: ['Cleo', 'Ben'] },
  ],
])('one in a lab says who sees it: %s', (inList, atTop, changes) => {
  const lab = { id: 'lab', name: 'Lab 3', instructors: ['Hart'], hasLink: true }
  const project = entry({ lab, ...changes })
  expect([whoHas(project), whoCanSee(project)]).toEqual([inList, atTop])
  const unseen = { ...project, lab: { ...lab, instructors: [] } }
  expect(whoHas(unseen)).toBe(inList.replace(', seen by Hart', ' · no instructor can see this now'))
  expect(whoCanSee(unseen)).toBe(whoHas(unseen))
  expect(whoCanSee(entry(changes))).toBe(whoHas(entry(changes)))
})

test('of many people, only the first are named', () => {
  expect(inWords(['Ann', 'Ben', 'Cleo', 'Dan'])).toBe('Ann, Ben, Cleo, and Dan')
  expect(inWords(['Ann', 'Ben', 'Cleo', 'Dan', 'Eve'])).toBe('Ann, Ben, Cleo, and 2 others')
})

test.each([
  ['just now', '2026-03-10T12:00:30'],
  // By the clock of the server, which can be ahead.
  ['just now', '2026-03-10T12:05:00'],
  ['1 minute ago', '2026-03-10T11:59:00'],
  ['59 minutes ago', '2026-03-10T11:00:59'],
  ['1 hour ago', '2026-03-10T11:00:00'],
  ['23 hours ago', '2026-03-09T12:30:00'],
  ['yesterday', '2026-03-09T11:00:00'],
  ['2 days ago', '2026-03-08T23:59:00'],
  ['29 days ago', '2026-02-09T00:01:00'],
  ['February 8, 2026', '2026-02-08T23:59:00'],
])('a change was %s', (expected, when) => {
  expect(howLongAgo(new Date(when), new Date('2026-03-10T12:00:40'))).toBe(expected)
})

// The page asks for a better name instead of sending one that will be refused.
test('a name is good if the server takes it', async () => {
  Site.install()
  const projects = new ServerProjects(BASE_URL)
  const isTaken = (name: string) => projects.create(name).then(() => true, () => false)
  for (const name of ['', 'lab', 'x'.repeat(MAX_NAME_LENGTH), 'x'.repeat(MAX_NAME_LENGTH + 1)]) {
    expect([name.length, problemWithProjectName(name) === null])
      .toEqual([name.length, await isTaken(name)])
  }
})
