import { describe, expect, test } from 'vitest'
import * as L from '../../src/lpm'
import { Frame } from '../../src/lpm/frame'

// A frame runs the program's own blocks through cursors rather than copying
// them (#792), and keeps `let`'s and `match`'s progress in the cursor rather
// than on fresh copies of the op. What raise.ts reads back must not change.

const frameOf = (blk: L.Blk): Frame => new Frame('f', L.Env.empty, blk)

describe('Frame cursors', () => {
  test('a fresh frame reads back as its block, the next op last', () => {
    const blk = [L.mkLit(1), L.mkLit(2), L.mkAp(1)]
    expect(frameOf(blk).remainingOps()).toEqual(blk.toReversed())
  })

  test('a pushed block runs before what remains of the one around it', () => {
    const f = frameOf([L.mkLit(1), L.mkLit(2)])
    f.popInstr()
    f.pushBlk([L.mkLit(3)])
    expect(f.remainingOps()).toEqual([L.mkLit(2), L.mkLit(3)])
    expect(f.popInstr()).toEqual(L.mkLit(3))
    expect(f.popInstr()).toEqual(L.mkLit(2))
    expect(f.isFinished()).toBe(true)
  })

  test('an empty block pushes nothing', () => {
    const f = frameOf([])
    f.pushBlk([])
    expect(f.isFinished()).toBe(true)
  })

  test("reentering reads back as a copy carrying the count, and leaves the program's op alone", () => {
    const op = L.mkMatch([[L.mkPLit(0), [L.mkLit('zero')]]])
    const f = frameOf([op, L.mkPopScope()])
    expect(f.popInstr()).toBe(op)
    expect(f.opIdx).toBe(0)
    f.reenter(1)
    const [, next] = f.remainingOps()
    expect(next).toEqual(L.mkMatch(op.branches, op.range, 1))
    expect(op.idx).toBe(0)
    expect(f.popInstr()).toBe(op)
    expect(f.opIdx).toBe(1)
  })

  test('the last op of a block can be reentered', () => {
    const op = L.mkLet([], [L.mkLit(1)])
    const f = frameOf([op])
    f.popInstr()
    expect(f.isFinished()).toBe(true)
    f.reenter(1)
    expect(f.popInstr()).toBe(op)
    expect(f.opIdx).toBe(1)
  })

  test('canTailCall looks through every block still running', () => {
    const f = frameOf([L.mkLit(1), L.mkPopScope()])
    f.popInstr()
    f.pushBlk([L.mkPopScope()])
    expect(f.canTailCall()).toBe(true)
    f.pushBlk([L.mkLit(2)])
    expect(f.canTailCall()).toBe(false)
  })

  test('canTailCall sees work left in an outer block', () => {
    // The innermost block holds only bookkeeping, but the one around it still
    // has an op to run, so the frame cannot be replaced.
    const f = frameOf([L.mkLit(1), L.mkLit(2)])
    f.popInstr()
    f.pushBlk([L.mkPopScope()])
    expect(f.canTailCall()).toBe(false)
  })
})
