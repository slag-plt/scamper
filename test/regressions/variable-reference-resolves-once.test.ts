import { describe, expect, test, vi } from 'vitest'
import * as S from '../../src/scheme/index.js'
import { Fiber } from '../../src/lpm/fiber.js'
import { diagnosticToError } from '../../src/scheme/diagnostic'
import { Env } from '../../src/lpm/lang.js'
import * as L from '../../src/lpm/index.js'
import { stepFiberWith } from '../util.js'

// https://github.com/slag-plt/scamper/issues/730
//
// `pixel-map` was slow enough to be unusable on a photo. The cause
// was not the algorithm -- `vector-map` already fills a result vector directly
// (#453) -- but the cost of a single variable reference, the most common op a
// program runs.
//
// `VarHandler` resolved each name *three* times: `has`, then `get`, then
// `isLocal`. Each one walked every local scope, the top level, and then every
// imported library, and step 3 of `Env.lookup` rebuilt the import list (two
// array allocations) on each walk. A name from the standard library -- which is
// most names, `vector-ref` and `vector-set!` included -- reached that step every
// time.
//
// Since #792 a program's locals are resolved to slots when it is loaded, and a
// name that is not local is looked up in the top level and imports once per
// environment (Env.lookupFree), so a reference walks nothing by name at all.
//
// As in tco-frame-depth (#316), the property is asserted by *counting* rather
// than by timing: a wall-clock budget goes flaky under parallel load, while the
// number of environment walks is exact and catches a regression on the first
// reference rather than once a program is visibly slow.

/** Runs `prog` to completion, counting var ops and walks of the environment by name. */
function countLookups(prog: L.Prog): { lookups: number; varOps: number } {
  const spy = vi.spyOn(Env.prototype, 'lookup')
  let varOps = 0
  try {
    const fiber = new Fiber(prog, S.mkInitialEnv())
    stepFiberWith(fiber, (f) => {
      // The op *about* to run, counted before the step pops it: the last of
      // the frame's remaining ops.
      const op = f.frames.at(-1)?.remainingOps().at(-1)
      if (op?.tag === 'var') varOps++
    })
    return { lookups: spy.mock.calls.length, varOps }
  } finally {
    spy.mockRestore()
  }
}

async function compileOrThrow(src: string): Promise<L.Prog> {
  const { prog, diagnostics } = await S.compile(src.trim())
  const errors = diagnostics.map((d) => diagnosticToError(d).toString())
  expect(errors).toEqual([])
  if (prog === undefined) throw new Error('compile produced no program')
  return prog
}

describe('a variable reference resolves its name once (#730)', () => {
  // A loop over a vector through the standard library: every iteration names
  // `vector-ref`, `vector-set!`, and `for-range`, none of which are local, so
  // each reference runs the full walk the bug tripled.
  const vectorMapOf = (n: number) => `
(define v (make-vector ${n.toString()} 1))
(define r (vector-map (lambda (x) (+ x 1)) v))
(vector-ref r 0)
`
  const vectorMap = vectorMapOf(40)

  test('no walk of the environment per variable reference', async () => {
    // Before the counts, a run in which the wrappers it calls resolve their
    // predicates, which they do once for the whole page.
    countLookups(await compileOrThrow(vectorMap))
    const short = countLookups(await compileOrThrow(vectorMap))
    const long = countLookups(await compileOrThrow(vectorMapOf(80)))
    // The only walks left are the ops prelude builds by hand, which nothing
    // resolves -- per call to `apply`, not per reference, so they must not grow
    // with the loop. Anything that does means a resolved `var` has gone back to
    // the environment by name.
    expect(short.varOps).toBeGreaterThan(100)
    expect(long.varOps).toBeGreaterThan(short.varOps)
    expect(long.lookups).toBe(short.lookups)
  })

  test('the vector is still mapped correctly', async () => {
    const prog = await compileOrThrow(vectorMap)
    const fiber = new Fiber(prog, S.mkInitialEnv())
    stepFiberWith(fiber)
    expect(fiber.lastResult).toBe(2)
  })
})
