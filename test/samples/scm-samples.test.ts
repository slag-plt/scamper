import { readdirSync, readFileSync } from 'node:fs'
import path from 'node:path'
import { describe, expect, test } from 'vitest'
import { localBackend, setBackend } from '../../src/fs'
import { NodeFileSystem } from '../../src/fs/node'
import { runProgram } from '../harness'

// The samples in samples/ are written to be read, but they are only worth
// reading if they still run. Nothing else in the suite would notice one going
// stale -- they are not compiled, imported, or linted -- so these run each one
// and insist it reported no errors. A rename in the standard library or a change
// to the surface syntax fails here rather than in front of a student.
//
// The bar is deliberately "it runs", not "it produces exactly this": a sample
// pinned to its own output would have to be re-blessed on every rendering
// change, a cost with no matching benefit.

const SAMPLES = path.resolve(import.meta.dirname, '../../samples')

/** How a reported error renders, whether from the compiler or the runtime. */
const ERROR = /^(Parser|Runtime|Docstring) error/m

function sample(name: string): string {
  return readFileSync(path.join(SAMPLES, name), 'utf-8')
}

/** Runs a sample, and insists that it shows something and reports no errors. */
async function check(name: string): Promise<void> {
  const log = await runProgram(sample(name))
  expect(log.filter((line) => ERROR.test(line))).toEqual([])
  expect(log.length).toBeGreaterThan(0)
}

describe('the .scm samples', () => {
  // showcase.scm is pure and runs anywhere, including under `npm run cli`;
  // libs.scm makes elements and reads a drawing's pixels, so jsdom is the tier
  // that can run it.
  test.each(['showcase.scm', 'libs.scm'])('%s runs without error', check, 30000)

  // Which everyone on the test server has (scripts/server/test-server). What a program
  // imports is an ordinary file of its project, and shows nothing by itself.
  const programs = readdirSync(path.join(SAMPLES, 'projects'), { recursive: true, encoding: 'utf-8' })
    .filter((name) => name.endsWith('.scm') && !/(words|patches)\.scm$/.test(name))
    .map((name) => path.join('projects', name))

  test.each(programs)('%s runs without error', async (name) => {
    setBackend(localBackend(await NodeFileSystem.create(path.join(SAMPLES, path.dirname(name)))))
    await check(name)
  })
})
