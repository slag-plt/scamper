// @vitest-environment node

// Whatever Yjs does with an edit counts against its time (#978). Here each step that looks
// at the time takes a millisecond of the two thousand.

import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import * as Y from 'yjs'

import { textIn } from '../../src/live/text'
import { applyInTime } from '../../server/src/apply-in-time'
import { madeEdit } from './made-edits'

const ADA = 5
const GRACE = 6
const PAGE = 7

/** Has a text of each of them, both of so many characters. */
function documentOf(length: number): Y.Doc {
  const document = new Y.Doc()
  Y.applyUpdate(document, madeEdit([ADA, GRACE].map((client) => (
    [client, 0, [{ is: 'text', text: 'x'.repeat(length) }]]))))
  return document
}

const times = <T>(count: number, make: (at: number) => T) =>
  Array.from({ length: count }, (_, at) => make(at))

/** Each kind of work, with how often is few and how often is too many. */
const edits: [string, number, number, (count: number) => Uint8Array][] = [
  // For each of them, Yjs looks for what is beside it, puts it there, and joins the two.
  ['new parts', 600, 900, (count) => madeEdit([[PAGE, 0, times(count, (at) => (
    at === 0 ? { is: 'text', text: 'a' } : { is: 'text', text: 'a', after: [PAGE, at - 1] }))]])],
  // It looks here too, which divides the text there, and joins that again.
  ['parts that it has', 900, 1500, (count) => madeEdit([[GRACE, 0, times(count, (at) => (
    { is: 'text', text: 'x', before: [ADA, at + 1] }))]])],
  ['deletions', 1900, 2100, (count) => madeEdit([], [[ADA, times(count, (at) => [2 * at, 1])]])],
]

describe('an edit', () => {
  let now = 0
  beforeEach(() => {
    now = 0
    vi.spyOn(performance, 'now').mockImplementation(() => now++)
  })
  afterEach(() => { vi.restoreAllMocks() })

  test.each(edits)('with few %s is applied', (_, few, _many, make) => {
    expect(() => { applyInTime(documentOf(5000), make(few)) }).not.toThrow()
  })

  test.each(edits)('fails with too many %s', (_, _few, many, make) => {
    expect(() => { applyInTime(documentOf(5000), make(many)) }).toThrow('too long')
    // Which does not count against anything that comes after.
    const next = documentOf(5000)
    textIn(next).insert(0, 'y')
    expect(textIn(next).length).toBe(10_001)
  })
})
