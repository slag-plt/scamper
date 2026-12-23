import { describe, expect, test } from 'vitest'
import { runProgram } from '../harness.js'

// Vector and map literals are *literal syntax*: what `[...]` and `{...}` mean
// must not depend on the surrounding program. Both hazards below were found
// reviewing the literals work (#334 / #325).
describe('a literal\'s meaning does not depend on user bindings', () => {
  test('a vector literal still builds a vector when `vector` is shadowed', async () => {
    // Regression: [...] used to expand to (vector ...), so binding `vector`
    // broke every vector literal with "Not a function or closure: 5".
    expect(await runProgram('(define vector 5)\n[1 2]')).toEqual([
      '(vector 1 2)',
    ])
    expect(await runProgram('(let ([vector 5]) [1 2])')).toEqual([
      '(vector 1 2)',
    ])
  })

  test('a map literal still builds a map when `vector`/`list` are shadowed', async () => {
    expect(await runProgram('(define list 5)\n(define vector 6)\n{"a" [1]}')).toEqual([
      '{"a" (vector 1)}',
    ])
  })

  // N.B., both literals do still expand to a `##...##` primitive -- but that
  // namespace is now reserved for the runtime by the parser rather than by
  // convention (#336), so rebinding one is a parse error instead of a form
  // that silently changes meaning. See internal-name-hygiene.test.ts.
  test('the internal primitive a literal depends on cannot be rebound', async () => {
    expect(await runProgram('(define ##mkVec## 5)\n[1 2]')).toEqual([
      expect.stringContaining(
        'The identifier "##mkVec##" is reserved for Scamper\'s internal use',
      ),
    ])
  })
})

describe('a map value is never mistaken for an AST node', () => {
  // Regression: the renderers took any object carrying a known `tag` string for
  // an AST node. Map literals made such an object constructible from source, so
  // {"tag" "lit"} printed as `void` (an empty Lit node) instead of as itself.
  // More of the same is in value-that-looks-like-syntax.test.ts (#812).
  test('a map with a "tag" key prints as a map', async () => {
    expect(await runProgram('{"tag" "lit"}')).toEqual(['{"tag" "lit"}'])
    expect(await runProgram('{"tag" "lit" "value" 1}')).toEqual([
      '{"tag" "lit" "value" 1}',
    ])
    expect(await runProgram('{"tag" "define"}')).toEqual(['{"tag" "define"}'])
    expect(await runProgram('{"tag" "plit"}')).toEqual(['{"tag" "plit"}'])
  })
})
