import { expect, test } from 'vitest'
import { bindingsOf } from '../../../src/app/web/composables/use-environment'
import { runtime_mkCtorFn, runtime_mkPredFn } from '../../../src/js/runtime'
import { Env } from '../../../src/lpm/lang'

test('what a struct form defined is left out, but not another name for it', () => {
  const leaf = runtime_mkCtorFn('leaf', [])
  const env = Env.empty.extendWithTopLevel(
    ['leaf', leaf],
    ['leaf?', runtime_mkPredFn('leaf')],
    ['t', leaf],
    ['x', 5],
  )
  expect(bindingsOf(env)).toEqual([['t', leaf], ['x', 5]])
  // Its errors still call it what the program did.
  expect(leaf.name).toBe('leaf')
})
