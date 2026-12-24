// @vitest-environment node
import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness'

// #508: a predicate written as `v instanceof <some DOM class>` throws outside
// the browser -- the CLI installs no DOM shim, so the identifier is simply not
// there and the call dies with `ReferenceError: HTMLElement is not defined`. A
// predicate that cannot answer "no" is worse than one that is absent:
// `(if (element? x) ... ...)` crashes on the branch that should have been the
// safe one. The answer outside the browser is `#f` -- there are no elements
// there -- so each of these guards its global with `typeof`.
//
// N.B., this file overrides the suite's jsdom environment on purpose. Under
// jsdom the DOM globals *are* defined and this bug is invisible, so a test
// there would pass for the wrong reason. Node is the CLI's own condition.
describe('#508: DOM-class predicates where there is no DOM', () => {
  test('the DOM globals really are absent here', () => {
    expect(typeof HTMLElement).toBe('undefined')
    expect(typeof AudioContext).toBe('undefined')
  })

  test('each one answers #f instead of throwing', async () => {
    const out = await runProgram(
      [
        '(import html)',
        '(import audio)',
        '(list (element? 5) (text-area? 5)',
        '      (button? 5) (context? 5) (audio-node? 5))',
      ].join('\n'),
    )
    expect(out).toEqual(['(list #f #f #f #f #f)'])
  })

  // Every contract declaring `element?` calls it, so `tag-set-children!` would
  // report the ReferenceError rather than its own contract violation.
  test('a contract declaring element? reports the contract violation', async () => {
    const out = await runProgram('(import html)\n(tag-set-children! 5)', {
      stripRanges: true,
    })
    expect(out).toEqual([
      'Runtime error: (tag-set-children!) expected an element as the first argument, received 5',
    ])
  })
})
