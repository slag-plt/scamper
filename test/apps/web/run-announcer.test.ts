import { describe, expect, test } from 'vitest'
import { describeRun, useRunAnnouncer } from '../../../src/app/web/composables/use-run-announcer'
import { ScamperError } from '../../../src/lpm'
import { mkLoc, mkRange } from '../../../src/lpm/range'

const errorOn = (line: number) =>
  new ScamperError('Runtime', 'oh no', undefined, mkRange(mkLoc(line, 1, 0), mkLoc(line, 2, 1)))

describe('what became of a run, in words', () => {
  test.each([
    ['Ran: 5 results', true, 5, []],
    ['Ran: 1 result', true, 1, []],
    ['Ran: no results', true, 0, []],
    ['Ran: 5 results, 1 error on line 7', true, 5, [errorOn(7)]],
    ['Ran: 2 errors, the first on line 7', true, 0, [errorOn(7), errorOn(9)]],
    ['Not run: 1 error on line 3', false, 0, [errorOn(3)]],
    ['Ran: 1 error', true, 0, [new ScamperError('Runtime', 'oh no')]],
    ['Ran: 1 error in words.scm', true, 0, [new ScamperError('Runtime', 'oh no', 'words.scm')]],
  ])('%s', (words, isRun, results, errors) => {
    expect(describeRun(isRun, results, errors)).toBe(words)
  })
})

describe('when something is said', () => {
  /** @returns how often something was said, after each of some runs with `results` */
  function run(...runs: { results: number; isAutomatic: boolean }[]) {
    let sends = 3
    const announcer = useRunAnnouncer(() => sends)
    return runs.map(({ results, isAutomatic }) => {
      announcer.begin()
      sends += results
      announcer.end(true, isAutomatic)
      return announcer.said.value.times
    })
  }

  test('an automatic run is only news if its outcome is another', () => {
    const isAutomatic = true
    expect(run(
      { results: 2, isAutomatic }, { results: 2, isAutomatic }, { results: 3, isAutomatic },
    )).toEqual([1, 1, 2])
  })

  test('someone who asks for a run always hears of it', () => {
    const isAutomatic = false
    expect(run({ results: 2, isAutomatic }, { results: 2, isAutomatic })).toEqual([1, 2])
  })

  test('another file is news in any case', () => {
    const announcer = useRunAnnouncer(() => 0)
    announcer.end(true, true)
    announcer.forget()
    expect(announcer.said.value.text).toBe('')
    announcer.end(true, true)
    expect(announcer.said.value).toEqual({ text: 'Ran: no results', times: 2 })
  })
})
