// @vitest-environment node

import { expect, test } from 'vitest'
import * as Y from 'yjs'
import { personOf, presenceOf } from '../../server/src/people'
import { textIn } from '../../src/live/text'

const colorOf = (id: string) => personOf({ id, name: 'Ada' }).color

test('someone always has the same color, whatever they are called', () => {
  expect(personOf({ id: 'a', name: 'Ada' }).color).toBe(personOf({ id: 'a', name: 'Grace' }).color)
})

// y-codemirror.next would take the cursors of two for one.
test('there are more colors than degrees', () => {
  const colors = Array.from({ length: 400 }, (_, i) => colorOf(`user-${i}`))
  expect(new Set(colors).size).toBe(400)
})

const ADA = { id: 'a', name: 'Ada' }

test('a cursor is passed on as y-codemirror.next has it', () => {
  const text = textIn(new Y.Doc())
  text.insert(0, 'one')
  for (const index of [0, 1, 3]) {
    const place = Y.createRelativePositionFromTypeIndex(text, index)
    const said = JSON.parse(JSON.stringify({ cursor: { anchor: place, head: place }, edits: 2 })) as unknown
    const { user, cursor, edits } = presenceOf(ADA, said)
    expect(user).toEqual(personOf(ADA))
    expect(edits).toBe(2)
    const { head } = cursor as { head: Y.RelativePosition }
    expect(Y.createAbsolutePositionFromRelativePosition(head, text.doc ?? new Y.Doc())?.index).toBe(index)
  }
})

// Each has kept the editors of others from showing any cursor, or is large.
test.each<unknown>([
  1, 'x', null, { item: {} }, { tname: 5 }, { tname: 'other', item: null },
  { type: { client: 1, clock: 1 } }, { tname: 'contents', item: { client: 1, clock: -1 } },
  { tname: 'contents', item: { client: 1.5, clock: 1 } }, { tname: 'contents', item: 'x' },
])('what is no cursor is not passed on: %j', (place) => {
  const end = { tname: 'contents', item: null }
  const nowhere = { user: personOf(ADA), cursor: null, edits: 0 }
  expect(presenceOf(ADA, { cursor: { anchor: end, head: end } }).cursor).not.toBeNull()
  expect(presenceOf(ADA, { cursor: { anchor: end, head: place }, edits: 'x' })).toEqual(nowhere)
  expect(presenceOf(ADA, { cursor: { anchor: place, head: end } })).toEqual(nowhere)
  expect(presenceOf(ADA, { cursor: place })).toEqual(nowhere)
  expect(presenceOf(ADA, place)).toEqual(nowhere)
})
