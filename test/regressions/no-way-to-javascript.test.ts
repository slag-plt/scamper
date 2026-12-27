import { describe, expect, test } from 'vitest'

import builtinLibs from '../../src/lib'
import { runProgram } from '../harness.js'

// A program runs in the page of whoever opens it. With one of the page's own objects in
// hand it could do whatever that person can, and there were ways to get one: the natives
// behind the contracts, by `js-var`, one of which reads any field of anything; an accessor
// that read fields which all objects inherit; and a map that passed for a struct or a
// function, since the tag that tells them apart was a key like any other.

describe('a program has no way to the objects of the page', () => {
  test.each([
    ['js-var', '(js-var "prelude_hashRef")', 'js-var'],
    [
      'a field that all objects inherit',
      '(define r (ref 1))\n(struct ref (constructor))\n(ref-constructor r)',
      'Accessor expects field constructor but it is not present in the given struct value',
    ],
    [
      'a map that passes for a struct',
      '(struct p (x))\n(p-x {"##scamperTag##" "struct" "##structKind##" "p" "x" 1})',
      'Accessor function expects a p',
    ],
    [
      'a map that passes for a function',
      '({"##scamperTag##" "closure" "params" [] "code" []})',
      'Not a function or closure',
    ],
  ])('not by %s', async (_, program, message) => {
    const output = await runProgram(program)
    expect(output).toHaveLength(1)
    expect(output[0]).toMatch(/^Runtime error/)
    expect(output[0]).toContain(message)
  })

  test('nor by a field that would have a struct inherit those of a function', async () => {
    expect(await runProgram(`
(struct box (__proto__))
(match (box map)
  [(box content) "one field"]
  [_ "the fields of map"])`)).toEqual(['"one field"'])
  })

  test('nor by a library function without a contract', () => {
    const open = [...builtinLibs].flatMap(([library, { bindings }]) =>
      [...bindings]
        .filter(([name, value]) => typeof value === 'function' && !name.startsWith('##'))
        .map(([name]) => `${library}: ${name}`))
    expect(open.sort()).toEqual([
      // These check what they are given by themselves.
      'prelude: lists-cars', 'prelude: lists-cdrs', 'prelude: lists-done?',
      // And these take nothing, or do nothing with it.
      'color: all-color-names', 'image: all-color-names', 'music: empty',
      'music: make-note-handlers', 'prelude: dark-mode?', 'reactive: on-key-down',
      'reactive: on-key-up', 'reactive: on-mouse-click', 'reactive: on-mouse-hover',
      'rex: rex-any-char', 'rex: rex-empty', 'rex: rex-none', 'runtime: any',
    ].sort())
  })
})
