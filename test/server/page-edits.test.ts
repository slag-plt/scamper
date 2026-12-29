// @vitest-environment node

// What is taken from a page of what Yjs can read (#978). What becomes of a page that sends
// anything else is live-documents.test.ts's business.

import { describe, expect, test } from 'vitest'
import * as Y from 'yjs'

import { textIn } from '../../src/live/text'
import { MAX_LENGTH, MAX_PARTS } from '../../server/src/documents'
import { isAllowed } from '../../server/src/page-edits'
import { madeEdit } from './made-edits'

/** Whose text is in the documents here. */
const ADA = 5
const PAGE = 6
const FAR = Number.MAX_SAFE_INTEGER - 1

function documentWith(text: string): Y.Doc {
  const document = new Y.Doc()
  document.clientID = ADA
  textIn(document).insert(0, text)
  return document
}

/** @returns what a page with `document` sends once it has made `edit` there */
function editOf(document: Y.Doc, edit: (text: Y.Text) => void): Uint8Array {
  const page = new Y.Doc()
  Y.applyUpdate(page, Y.encodeStateAsUpdate(document))
  page.transact(() => { edit(textIn(page)) })
  return Y.encodeStateAsUpdate(page, Y.encodeStateVector(document))
}

describe('an edit is not taken', () => {
  test.each([
    ['with a part of no length', madeEdit([[PAGE, 0, [{ is: 'text', text: '' }]]])],
    ['that deletes nothing', madeEdit([], [[ADA, [[1, 0]]]])],
    ['with what is left of a list', madeEdit([[PAGE, 0, [{ is: 'collected', length: 1 }]]])],
    ['by an id that is too large', madeEdit([[FAR, 0, [{ is: 'text', text: 'a' }]]])],
    ['that is too far on', madeEdit([[PAGE, FAR, [{ is: 'text', text: 'a' }]]])],
    ['with a part that is too long', madeEdit([[PAGE, 0, [{ is: 'deleted', length: FAR }]]])],
    ['with a gap that is too long', madeEdit([[PAGE, 0, [{ is: 'skipped', length: FAR }]]])],
    ['after what is too far on', madeEdit([[PAGE, 0, [
      { is: 'text', text: 'a', after: [ADA, FAR] }]]])],
    ['before what is by too large an id', madeEdit([[PAGE, 0, [
      { is: 'text', text: 'a', before: [FAR, 0] }]]])],
    ['that deletes what is too far on', madeEdit([], [[ADA, [[FAR, 1]]]])],
    ['that deletes the same twice', madeEdit([], [[ADA, [[0, 2], [1, 2]]]])],
    ['that deletes backwards', madeEdit([], [[ADA, [[2, 1], [0, 1]]]])],
    ['with one page twice', madeEdit([
      [PAGE, 5, [{ is: 'text', text: 'a' }]], [PAGE, 0, [{ is: 'text', text: 'a' }]]])],
    ['of a thousand pages and more', madeEdit(Array.from({ length: 1001 }, (_, at) => (
      [PAGE + at, 0, [{ is: 'text', text: 'a' }]])))],
    // Yjs goes through them all for each part that has to wait.
    ['of as many pages that bring nothing', madeEdit(Array.from({ length: 1001 }, (_, at) => (
      [PAGE + at, 0, []])))],
    ['after what the same page typed later', madeEdit([[PAGE, 0, [
      { is: 'text', text: 'a', after: [PAGE, 1] }, { is: 'text', text: 'b' }]]])],
    ['before itself', madeEdit([[PAGE, 0, [{ is: 'text', text: 'a', before: [PAGE, 0] }]]])],
    ['that deletes too many pieces', madeEdit([], [[ADA, Array.from(
      { length: MAX_PARTS }, (_, at): [number, number] => [2 * at, 1])]])],
    ['that deletes nothing of too many pages', madeEdit([], Array.from(
      { length: MAX_PARTS + 1 }, (_, at) => [at, []]))],
    ['in too many parts', madeEdit([[PAGE, 0, Array.from({ length: MAX_PARTS + 1 }, () => (
      { is: 'text', text: 'a' }))]])],
  ])('%s', (_, update) => {
    expect(isAllowed(documentWith('one two'), update)).toBe(false)
  })
})

test('an edit may leave out what the server has not seen yet', () => {
  const update = madeEdit([[PAGE, 0, [
    { is: 'text', text: 'a' }, { is: 'skipped', length: 3 }, { is: 'text', text: 'b' }]]])
  expect(isAllowed(documentWith('one'), update)).toBe(true)
})

describe('in a document that is almost full', () => {
  const full = documentWith('x'.repeat(MAX_LENGTH - 1))

  test.each([
    ['one more', true, (text: Y.Text) => { text.insert(5, 'y') }],
    ['two more', false, (text: Y.Text) => { text.insert(5, 'yy') }],
    ['as much as it deletes, and one', true, (text: Y.Text) => {
      text.delete(100, 10)
      text.delete(5, 10)
      text.insert(50, 'y'.repeat(21))
    }],
    ['more than it deletes, and one', false, (text: Y.Text) => {
      text.delete(100, 10)
      text.delete(5, 10)
      text.insert(50, 'y'.repeat(22))
    }],
  ])('an edit may add %s: %s', (_, isRight, edit) => {
    expect(isAllowed(full, editOf(full, edit))).toBe(isRight)
  })

  test('what is typed and deleted at once does not count', () => {
    // As text, which an editor keeps to undo what it did.
    const update = madeEdit(
      [[PAGE, 0, [{ is: 'text', text: 'y'.repeat(1000), before: [ADA, 0] }]]],
      [[PAGE, [[0, 999]]]])
    expect(isAllowed(full, update)).toBe(true)
  })

  test('nor does what it has already, whether that was deleted or not', () => {
    const document = documentWith('x'.repeat(MAX_LENGTH))
    expect(isAllowed(document, Y.encodeStateAsUpdate(document))).toBe(true)
    const page = documentWith('')
    Y.applyUpdate(page, Y.encodeStateAsUpdate(document))
    const before = Y.encodeStateAsUpdate(document)
    textIn(document).delete(0, 100)
    expect(isAllowed(document, before)).toBe(true)
  })
})
