// The native contract check on its own (#734): which calls it accepts, and
// what it hands the wrapped value. test/libs/contract-parity.test.ts checks
// that it agrees with the Scheme wrapper on every library binding.
import { describe, expect, test } from 'vitest'
import * as L from '../../src/lpm'
import { compileContract } from '../../src/lpm/native-contract'

const PREDS: Record<string, L.JsFunction> = {
  'number?': (v) => typeof v === 'number',
  'string?': (v) => typeof v === 'string',
  'pair?': (v) => L.isPair(v),
  'throws?': () => {
    throw new L.ScamperError('Runtime', 'a predicate failed')
  },
  'answers-5?': () => 5,
}
const resolve = (name: string): L.JsFunction | undefined => PREDS[name]

/** `spec` compiled, failing the test if it does not compile. */
function check(spec: L.ContractSpec): L.NativeCheck {
  const c = compileContract(spec, resolve)
  if (c === undefined) throw new Error('did not compile')
  return c
}

const list = (...vs: L.Value[]): L.Value => L.vectorToList(vs)

describe('compileContract', () => {
  test('a fixed parameter: exactly its arity, each argument checked', () => {
    const c = check({ params: ['number?', 'string?'], optParams: [] })
    expect(c([1, 'a'])).toEqual([1, 'a'])
    expect(c([1, 2])).toBeUndefined()
    expect(c([1])).toBeUndefined()
    expect(c([1, 'a', 2])).toBeUndefined()
  })

  test('an optional parameter: void skips the check, and a missing one is padded', () => {
    const c = check({ params: ['string?'], optParams: ['number?', 'number?'] })
    expect(c(['a'])).toEqual(['a', undefined, undefined])
    expect(c(['a', 1])).toEqual(['a', 1, undefined])
    expect(c(['a', undefined, 2])).toEqual(['a', undefined, 2])
    expect(c(['a', 'b'])).toBeUndefined()
    expect(c(['a', 1, 2, 3])).toBeUndefined()
  })

  test('a rest parameter: any number, each checked, after the optionals', () => {
    const c = check({ params: [], optParams: ['string?'], restParam: 'number?' })
    expect(c([])).toEqual([undefined])
    expect(c(['a', 1, 2])).toEqual(['a', 1, 2])
    expect(c(['a', 1, 'b'])).toBeUndefined()
  })

  test('or/p and list-of', () => {
    const c = check({
      params: [{ or: ['number?', 'pair?'] }, { listOf: { or: ['number?', 'string?'] } }],
      optParams: [],
    })
    expect(c([1, list(1, 'a')])).toEqual([1, list(1, 'a')])
    expect(c([L.mkPair(1, 2), null])).toEqual([L.mkPair(1, 2), null])
    expect(c(['a', null])).toBeUndefined()
    expect(c([1, list(1, true)])).toBeUndefined()
    expect(c([1, [1]])).toBeUndefined()
  })

  test('a predicate that throws, or answers a non-boolean, defers to the wrapper', () => {
    expect(check({ params: ['throws?'], optParams: [] })([1])).toBeUndefined()
    expect(check({ params: ['answers-5?'], optParams: [] })([1])).toBeUndefined()
    // ...even inside or/p, where a later disjunct would have said yes: the
    // wrapper's `if` reports the first one.
    const c = check({ params: [{ or: ['answers-5?', 'number?'] }], optParams: [] })
    expect(c([1])).toBeUndefined()
  })

  test('a name that is not a native does not compile', () => {
    expect(compileContract({ params: ['nope?'], optParams: [] }, resolve)).toBeUndefined()
    expect(
      compileContract({ params: [], optParams: [], restParam: { listOf: 'nope?' } }, resolve),
    ).toBeUndefined()
  })
})
