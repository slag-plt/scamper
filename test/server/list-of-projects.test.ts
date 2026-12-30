// @vitest-environment node

import type { Pool } from 'mysql2/promise'
import { expect, test } from 'vitest'

import { MariaDbProjects } from '../../server/src/mariadb-stores'

// Someone can have any number of projects, and share each. The members of all of them were
// gone through once for each (#987): that took 11 seconds for these, in which the server did
// nothing for anyone else. What the list has is projects.test.ts's business.
test('listing thousands of shared projects does not take seconds', async () => {
  const ids = Array.from({ length: 30_000 }, (_, i) => `project ${i.toString()}`)
  const projects = ids.map((id) => ({
    id, name: id, owner: 'Ada', role: 'owner', isScratch: 0, isArchived: 0, changedAt: new Date(0),
  }))
  const members = ids.map((id) => ({ project_id: id, name: `partner in ${id}` }))
  const answers = [projects, members]
  const sql = { query: () => Promise.resolve([answers.shift()]) } as unknown as Pool

  const start = performance.now()
  const listed = await new MariaDbProjects(sql).list('ada')
  expect(performance.now() - start).toBeLessThan(1000)
  expect(listed.map(({ others }) => others)).toEqual(ids.map((id) => [`partner in ${id}`]))
})
