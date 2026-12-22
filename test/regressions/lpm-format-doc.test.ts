import { readFileSync } from 'fs'
import { resolve } from 'path'
import { expect, test } from 'vitest'
import * as L from '../../src/lpm'

// docs/lpm-format.md specifies the serialized form src/lpm/serialize.ts writes
// (#489). These keep the two in step: every tag the format has is in the
// document's tables, and the document states the version the code writes.

const doc = readFileSync(resolve(import.meta.dirname, '../../docs/lpm-format.md'), 'utf-8')

// Records rather than arrays, so a new op, statement or pattern in lang.ts is
// a type error here until it is listed -- and then a failure until documented.
// A probe is never written, so it is not part of the format.
const opTags: Record<Exclude<L.Ops['tag'], 'probe'>, true> = {
  lit: true, var: true, cls: true, ap: true, 'ap-spread': true, let: true, if: true,
  match: true, hole: true, 'pop-scope': true, 'push-handler': true, 'pop-handler': true,
}
const stmtTags: Record<L.Stmt['tag'], true> = {
  define: true, disp: true, stmtexp: true, import: true, export: true,
}
const patTags: Record<L.Pat['tag'], true> = {
  pwild: true, plit: true, pvar: true, pctor: true, pvec: true,
}

/** @returns the tags in the first column of the table under `heading`. */
function tableTags(heading: string): string[] {
  const section = doc.split(`\n## ${heading}\n`)[1]?.split('\n## ')[0] ?? ''
  return [...section.matchAll(/^\| `([a-z-]+)` \|/gm)].map((m) => m[1]).filter((t) => t !== 'tag') // the header row
}

test.for([
  ['Ops', opTags], ['Statements', stmtTags], ['Patterns', patTags],
] as [string, Record<string, true>][])('the %s table lists every tag', ([heading, tags]) => {
  expect(tableTags(heading).sort()).toEqual(Object.keys(tags).sort())
})

test('the document states the version the code writes', () => {
  expect(doc).toMatch(new RegExp(`^Format version: ${String(L.LPM_FORMAT_VERSION)}$`, 'm'))
  expect(doc).toContain(`{"lpm": ${String(L.LPM_FORMAT_VERSION)}, "prog"`)
})
