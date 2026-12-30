// @vitest-environment node

import { beforeEach, describe, expect, test } from 'vitest'

import { MAX_IDS, PageIds } from '../../server/src/page-ids'

let ids: PageIds<object>
const [hers, alsoHers, theirs] = [{}, {}, {}]

beforeEach(() => { ids = new PageIds() })

describe('an id', () => {
  test('is that of the page that says so first, and of no other person', () => {
    expect(ids.claim(hers, 'ada', 1)).toBe(true)
    expect(ids.claim(theirs, 'ben', 1)).toBe(false)
    expect([ids.isOwn(hers, 1), ids.isOwn(theirs, 1)]).toEqual([true, false])
    expect(ids.claim(theirs, 'ben', 2)).toBe(true)
  })

  test('is also that of the page once it has connected again', () => {
    ids.claim(hers, 'ada', 1)
    expect(ids.claim(alsoHers, 'ada', 1)).toBe(true)
  })

  test('is the only one of its page', () => {
    ids.claim(hers, 'ada', 1)
    expect(ids.claim(hers, 'ada', 2)).toBe(false)
    expect(ids.claim(hers, 'ada', 1)).toBe(true)
  })

  test('is not taken by claiming many others', () => {
    ids.claim(hers, 'ada', 1)
    for (let id = 2; id < 2 * MAX_IDS; id++) ids.claim({}, 'ben', id)
    expect(ids.claim(theirs, 'ben', 1)).toBe(false)
    // Which are forgotten instead.
    expect(ids.claim(alsoHers, 'ada', 2)).toBe(true)
  })
})

describe('what is typed under an id', () => {
  test('is only taken from others until the server has all that its page typed', () => {
    ids.claim(hers, 'ada', 1)
    expect(ids.mayTypeAs('ben', 1)).toBe(true)
    ids.synced(hers)
    expect([ids.mayTypeAs('ben', 1), ids.mayTypeAs('ada', 1)]).toEqual([false, true])
  })

  // As the pages of the IDE do.
  test('is also not once their page has said who it is, after that', () => {
    ids.synced(hers)
    expect(ids.mayTypeAs('ben', 1)).toBe(true)
    ids.claim(hers, 'ada', 1)
    expect(ids.mayTypeAs('ben', 1)).toBe(false)
  })

  test('is taken from others again if the server may have lost it, and is still not theirs', () => {
    ids.claim(hers, 'ada', 1)
    ids.synced(hers)
    ids.forgetSynced()
    expect(ids.mayTypeAs('ben', 1)).toBe(true)
    expect(ids.claim(theirs, 'ben', 1)).toBe(false)
    ids.synced(hers)
    expect(ids.mayTypeAs('ben', 1)).toBe(false)
  })
})
