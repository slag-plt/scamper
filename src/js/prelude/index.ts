import * as L from '../../lpm'
import MessageRenderer from '../../lpm/renderers/message.js'
import TextRenderer from '../../lpm/renderers/text.js'
import { isDarkMode } from '../../theme/dark-mode.js'

export * from './files.js'

// `error` raises a runtime error carrying `msg`. It's an ordinary procedure
// (not a special form): it throws a ScamperError whose source is fixed to
// "error" but leaves the range unset, so applyFn attributes it to the call
// site (applyFn fills range/source only when unset). Bound via
// `(define error (js-var "prelude_error"))`.
//
// One argument, deliberately. R7RS spells this `(error msg irritant ...)`, but
// Scamper shows only the message -- so accepting irritants would take them and
// silently drop them, which is worse than saying the arity is wrong.
export const prelude_error: L.JsFunction = L.nameFn('error', (msg: L.Value): L.Value => {
  if (typeof msg !== 'string') {
    throw new L.ScamperError(
      'Runtime',
      `expected a string, received ${MessageRenderer.render(msg)}`,
      undefined,
      undefined,
      'error',
    )
  }
  throw new L.ScamperError('Runtime', msg, undefined, undefined, 'error')
})

// `apply` can't be a plain JS function -- JS can't call a Scamper closure -- so
// its native implementation is the minimal LPM closure
// `(lambda (f args) «ap-spread»)`: push f and args, then the ap-spread op does
// the runtime-arity spread-and-call. Bound to `apply` in prelude.scm via
// `(js-var "prelude_apply")`. The `call` field is never invoked (the VM applies
// a closure by pushing a frame, not by calling `.call`).
export const prelude_apply: L.Value = L.mkClosure(
  ['f', 'args'],
  [L.mkVar('f'), L.mkVar('args'), L.mkApSpread()],
  undefined,
  () => {
    throw new L.ICE('prelude_apply', 'apply closure.call must never be invoked')
  },
  'apply',
  undefined,
  'builtin', // a library procedure: a trace steps over it (see CodeOrigin)
)

// `with-handler` installs an exception handler around a thunk. Like `apply`, it
// can't be a plain JS function (it drives the fiber's handler stack), so it's a
// builtin closure: `[push-handler, (thunk), pop-handler]` -- install the handler,
// run the thunk under it, uninstall on normal completion. On a raised error the
// fiber unwinds to this frame and applies `handler` to the error's message (see
// Fiber.handleError). Validating that `handler`/`thunk` are procedures is left to
// the contract wrapper generated from its prelude.scm docstring, which runs
// BEFORE this closure's push-handler -- so a bad argument is a plain error, not
// one the handler would catch (this is what the old `check-fn` op did).
export const prelude_withHandler: L.Value = L.mkClosure(
  ['handler', 'thunk'],
  [
    L.mkVar('handler'),
    L.mkVar('thunk'),
    L.mkPushHandler(),
    L.mkAp(0),
    L.mkPopHandler(),
  ],
  undefined,
  () => {
    throw new L.ICE('prelude_withHandler', 'closure.call must never be invoked')
  },
  'with-handler',
  undefined,
  'builtin', // a library procedure: a trace steps over it (see CodeOrigin)
)

// Equivalence predicates (6.1)

// All three of R7RS's equivalence predicates are here. `equal?` is structural;
// `eqv?` asks whether two values are the same value, which is what a lesson on
// aliasing needs of a `ref` cell. R7RS allows `eq?` to be finer than `eqv?`, but
// under Scamper's representation there is nothing for it to be finer about --
// every atom is a Javascript primitive except `char`, which `L.eqv` unwraps --
// so `eq?` is bound to this same native (see src/lib/prelude.scm).

export function prelude_equalQ(x: L.Value, y: L.Value): boolean {
  return L.equals(x, y)
}

export function prelude_eqvQ(x: L.Value, y: L.Value): boolean {
  return L.eqv(x, y)
}

// Numbers (6.2)

export function prelude_numberQ(x: L.Value): boolean {
  return typeof x === 'number'
}

export function prelude_realQ(x: L.Value): boolean {
  return typeof x === 'number' && Number.isFinite(x)
}

export function prelude_integerQ(x: L.Value): boolean {
  return typeof x === 'number' && Number.isInteger(x)
}

// A size is a non-negative integer, which `integer?` cannot say and the
// numeric predicates cannot compose into a single name (#675). Exported to
// students in its own right, in the style of `nonempty-list?`: a predicate that
// exists because a contract needed it is still one worth being able to call.
// Typed as a predicate rather than a plain boolean so the three size guards
// below narrow with it, the way they narrow with `L.isNumber`.
export function prelude_nonnegativeIntegerQ(x: L.Value): x is number {
  return L.isNumber(x) && Number.isInteger(x) && x >= 0
}

// A count to choose *from* is a positive integer, which is not the same notion
// as a size (#679). A size may be zero -- the empty list is the right answer to
// a request for nothing -- but there is no number to draw from zero candidates,
// so `random` needs its own predicate rather than #675's. Exported to students
// in its own right, like its neighbour above. Typed as a predicate so the guard
// below narrows with it.
export function prelude_positiveIntegerQ(x: L.Value): x is number {
  return L.isNumber(x) && Number.isInteger(x) && x > 0
}

// N.B., we don't implement the following functions:
//   (complex? obj)
//   (rational? obj)
//   (exact? z)
//   (inexact? z)
//   (exact->integer? z)
//   (finite? z)
//   (infinite? z)

// Because we only implement the subset of numbers corresponding to the
// Javascript numeric stack: number -> real -> integer

export function prelude_nanQ(x: L.Value): boolean {
  return Number.isNaN(x)
}

// The five numeric comparisons are variadic, per R7RS: each holds when its
// arguments are monotonic under the operator, so `(< 1 2 0 3)` is `#f`. They
// share `pairwiseSatisfies` (defined with the character comparisons below)
// with their `char` and `string` counterparts, which gives three properties
// the report asks for: NaN compares false against everything in Javascript, so
// any NaN argument fails a pair and the whole call is `#f`; `-0.0 === 0.0`, so
// the two zeroes are not distinguished; and every adjacent pair is checked,
// which is what makes the answer right for a non-monotonic run.

// N.B., `<`, `<=` and `>` re-narrow their arguments (#553) because prelude's
// own `for-range` and `sort` name them at top level, which reaches them behind
// their contract wrappers -- and Javascript compares strings quite happily, so
// an unchecked `(< "a" "b")` answered `#t` rather than raising. `>=` and `=`
// are left bare: no library definition calls either, and the natives that no
// library reaches are recorded as unguarded rather than guarded one by one.
// test/regressions/library-native-bypass-surface.test.ts is what notices if
// that ever stops being true.
//
// The re-narrowing is a *type* guard only; none of the five guards its arity
// (#648). A short call cannot reach here: a student's goes through the
// contract, which now demands two arguments, and the three library calls that
// bypass it -- `(< beg end)` and `(> beg end)` in for-range, `(<= (length l) 1)`
// in sort -- are literal two-argument sites. An arity guard would be code no
// program can run.

/**
 * Whether `xs` is two numbers, the call a student almost always writes. The
 * arithmetic natives answer it directly rather than through their variadic
 * `every` and `reduce` (#793); any other call takes the general path, which
 * raises the same errors it always has.
 */
function isTwoNumbers(xs: L.Value[]): xs is [number, number] {
  return xs.length === 2 && typeof xs[0] === 'number' && typeof xs[1] === 'number'
}

export function prelude_lt(...xs: L.Value[]): boolean {
  if (isTwoNumbers(xs)) { return xs[0] < xs[1] }
  if (!xs.every(L.isNumber)) {
    throw new L.ScamperError('Runtime', '<: expected numbers')
  }
  return pairwiseSatisfies((a, b) => a < b, xs)
}

export function prelude_leq(...xs: L.Value[]): boolean {
  if (isTwoNumbers(xs)) { return xs[0] <= xs[1] }
  if (!xs.every(L.isNumber)) {
    throw new L.ScamperError('Runtime', '<=: expected numbers')
  }
  return pairwiseSatisfies((a, b) => a <= b, xs)
}

export function prelude_gt(...xs: L.Value[]): boolean {
  if (isTwoNumbers(xs)) { return xs[0] > xs[1] }
  if (!xs.every(L.isNumber)) {
    throw new L.ScamperError('Runtime', '>: expected numbers')
  }
  return pairwiseSatisfies((a, b) => a > b, xs)
}

export function prelude_geq(...xs: L.Value[]): boolean {
  if (isTwoNumbers(xs)) { return xs[0] >= xs[1] }
  if (!xs.every(L.isNumber)) {
    throw new L.ScamperError('Runtime', '>=: expected numbers')
  }
  return pairwiseSatisfies((a, b) => a >= b, xs)
}

export function prelude_eq(...xs: L.Value[]): boolean {
  if (isTwoNumbers(xs)) { return xs[0] === xs[1] }
  if (!xs.every(L.isNumber)) {
    throw new L.ScamperError('Runtime', '=: expected numbers')
  }
  return pairwiseSatisfies((a, b) => a === b, xs)
}

export function prelude_zeroQ(x: number): boolean {
  return x === 0
}

export function prelude_positiveQ(x: number): boolean {
  return x > 0
}

export function prelude_negativeQ(x: number): boolean {
  return x < 0
}

export function prelude_oddQ(x: number): boolean {
  return (x & 1) === 1
}

export function prelude_evenQ(x: number): boolean {
  return (x & 1) !== 1
}

export function prelude_max(...xs: number[]): number {
  return Math.max(...xs)
}

export function prelude_min(...xs: number[]): number {
  return Math.min(...xs)
}

/**
 * Raises unless `xs` holds the one argument a reducer with no unit needs.
 * `-` and `/` fold without an initial value, so no arguments at all is a raw
 * "Reduce of empty array" from Javascript. #517 narrowed both docstrings to
 * `(op v1 & v2)` so a student's call is turned away by an arity error; this
 * re-narrows it for a call that reaches the native without a contract (#553).
 * Shared because the two are the same check word for word, unlike the type
 * checks, each of which has to name its own procedure and expected type.
 */
function requireOneArgument(who: string, xs: L.Value[]): void {
  if (xs.length === 0) {
    throw new L.ScamperError('Runtime', `${who}: expected at least 1 argument`)
  }
}

/**
 * Raises the "not a number" error the Math.* wrappers all share (#650).
 * Only the `typeof` test stays in each body, so the wrapper is still one
 * inlinable line; the message and the throw live here, since they are the same
 * word for word apart from the procedure's name.
 *
 * Deliberately not variadic: a `...xs` helper taking the arguments themselves
 * allocates on every call and cannot be inlined, which measured 8-13x dearer
 * than the test it would replace. `expt` therefore writes its own two-argument
 * check inline, as `quotient` does.
 */
function notANumber(who: string): never {
  throw new L.ScamperError('Runtime', `${who}: expected a number`)
}

export function prelude_plus(...xs: L.Value[]): number {
  // From 0, as the fold below is, so `(+ -0.0 -0.0)` stays 0.
  if (isTwoNumbers(xs)) { return 0 + xs[0] + xs[1] }
  if (!xs.every(L.isNumber)) {
    throw new L.ScamperError('Runtime', '+: expected numbers')
  }
  return xs.reduce((a, b) => a + b, 0)
}

export function prelude_minus(...xs: L.Value[]): number {
  if (isTwoNumbers(xs)) { return xs[0] - xs[1] }
  requireOneArgument('-', xs)
  if (!xs.every(L.isNumber)) {
    throw new L.ScamperError('Runtime', '-: expected numbers')
  }
  return xs.length === 1 ? -xs[0] : xs.reduce((a, b) => a - b)
}

export function prelude_times(...xs: number[]): number {
  if (isTwoNumbers(xs)) { return xs[0] * xs[1] }
  return xs.reduce((a, b) => a * b, 1)
}

export function prelude_div(...xs: number[]): number {
  // N.B., no library definition calls `/`, so it takes only the arity floor
  // above -- the half of `-`'s guard that is shared -- and not the type check,
  // which would be a guard on a native outside the bypass surface (#553).
  requireOneArgument('/', xs)
  // `/` folds left-to-right; unary `(/ x)` means `1/x`. Any zero divisor
  // anywhere in the chain errors rather than producing Infinity/NaN.
  const divide = (a: number, b: number): number => {
    if (b === 0) {
      throw new L.ScamperError('Runtime', '/: division by zero')
    }
    return a / b
  }
  return xs.length === 1 ? divide(1, xs[0]) : xs.reduce(divide)
}

export function prelude_abs(x: L.Value): number {
  if (typeof x !== 'number') notANumber('abs')
  return Math.abs(x)
}

// N.B., not implementing the composite division functions:
//   (floor / n1 n2)
//   (floor-quotient n1 n2)
//   (floor-remainder n1 n2)
//   (truncate/ n1 n2)
//   (truncate-quotient n1 n2)
//   (truncate-remainder n1 n2)
// To avoid clutter in the documentation.

export function prelude_quotient(x: L.Value, y: L.Value): number {
  // Guarded against a zero divisor but never against a non-number, so
  // `(quotient "a" 2)` was `Math.trunc(NaN)` -- NaN, silently. `sort` names
  // this one at top level, so its `integer?` contract does not run (#553).
  if (!L.isNumber(x) || !L.isNumber(y)) {
    throw new L.ScamperError('Runtime', 'quotient: expected numbers')
  }
  if (y === 0) {
    throw new L.ScamperError('Runtime', 'quotient: division by zero')
  }
  return Math.trunc(x / y)
}

export function prelude_remainder(x: number, y: number): number {
  if (y === 0) {
    throw new L.ScamperError('Runtime', 'remainder: division by zero')
  }
  return x % y
}

export function prelude_modulo(x: number, y: number): number {
  if (y === 0) {
    throw new L.ScamperError('Runtime', 'modulo: division by zero')
  }
  return ((x % y) + y) % y
}

// TODO: implement:
//   (gcd n1 ...)
//   (lcm n1 ...)

// N.B., we don't implement:
//   (numerator q)
//   (denominator q)
// Since we don't implement rationals.

export function prelude_floor(x: L.Value): number {
  if (typeof x !== 'number') notANumber('floor')
  return Math.floor(x)
}

export function prelude_ceiling(x: L.Value): number {
  if (typeof x !== 'number') notANumber('ceiling')
  return Math.ceil(x)
}

export function prelude_truncate(x: L.Value): number {
  if (typeof x !== 'number') notANumber('truncate')
  return Math.trunc(x)
}

export function prelude_round(x: L.Value): number {
  if (typeof x !== 'number') notANumber('round')
  return Math.round(x)
}

// N.B., we don't implement:
//   (rationalize x y)
// Because we don't implement rationals.

export function prelude_sqr(x: number): number {
  return x * x
}

export function prelude_sqrt(x: L.Value): number {
  if (typeof x !== 'number') notANumber('sqrt')
  return Math.sqrt(x)
}

// N.B., we don't implement:
//   (exact-integer-sqrt k)
// To avoid polluting the documentation.

export function prelude_expt(x: L.Value, y: L.Value): number {
  if (typeof x !== 'number' || typeof y !== 'number') {
    throw new L.ScamperError('Runtime', 'expt: expected numbers')
  }
  return Math.pow(x, y)
}

// N.B., we don't implement:
//   (make-rectangular x1 x2)   ...probably not!
//   (make-polar x3 x4)         ...probably not!
//   (real-part z)              ...probably not!
//   (imag-part z)              ...probably not!
//   (magnitude z)              ...probably not!
//   (angle z)                  ...probably not!
// Because we don't implement complex numbers.

export function prelude_numberToString(x: number): string {
  return x.toString()
}

export function prelude_valueToString(v: L.Value): string {
  return TextRenderer.render(v)
}

/** The digits of base 36, in order; a prefix of them spells any smaller base. */
const RADIX_DIGITS = '0123456789abcdefghijklmnopqrstuvwxyz'

export function prelude_stringToNumber(s: string, radix?: number): number | boolean {
  // N.B., per R7RS, return #f when the string does not denote a number.
  if (radix === undefined || radix === 10) {
    // 10 is R7RS's default radix, so it must answer exactly as omitting it does.
    if (/^[+-]?\d+$/.test(s)) {
      return parseInt(s)
    } else if (/^[+-]?(\d+|(\d*\.\d+)|(\d+\.\d*))([eE][+-]?\d+)?$/.test(s)) {
      return parseFloat(s)
    } else {
      return false
    }
  }
  if (radix < 2 || radix > 36) {
    throw new L.ScamperError(
      'Runtime',
      `string->number: radix ${MessageRenderer.render(radix)} is not between 2 and 36`,
    )
  }
  // Validate before parseInt: it prefix-parses ("12abc" -> 12), tolerates
  // surrounding whitespace, and truncates at a dot ("101.1" base 2 -> 5). Only
  // integer numerals are accepted here; R7RS permits a fractional numeral in
  // any base, but parseInt cannot read one.
  const re = new RegExp(`^[+-]?[${RADIX_DIGITS.slice(0, radix)}]+$`, 'i')
  return re.test(s) ? parseInt(s, radix) : false
}

// Additional functions from racket/base

export function prelude_exp(x: L.Value): number {
  if (typeof x !== 'number') notANumber('exp')
  return Math.exp(x)
}

export function prelude_log(x: L.Value): number {
  if (typeof x !== 'number') notANumber('log')
  return Math.log(x)
}

export function prelude_sin(x: L.Value): number {
  if (typeof x !== 'number') notANumber('sin')
  return Math.sin(x)
}

export function prelude_cos(x: L.Value): number {
  if (typeof x !== 'number') notANumber('cos')
  return Math.cos(x)
}

export function prelude_tan(x: L.Value): number {
  if (typeof x !== 'number') notANumber('tan')
  return Math.tan(x)
}

export function prelude_asin(x: L.Value): number {
  if (typeof x !== 'number') notANumber('asin')
  return Math.asin(x)
}

export function prelude_acos(x: L.Value): number {
  if (typeof x !== 'number') notANumber('acos')
  return Math.acos(x)
}

export function prelude_atan(x: L.Value): number {
  if (typeof x !== 'number') notANumber('atan')
  return Math.atan(x)
}

export function prelude_equalsEps(eps: number): L.Value {
  const name = `=-(${eps})`
  const ret = function (x: number, y: number): boolean {
    return Math.abs(x - y) <= eps
  }
  L.nameFn(name, ret)
  return ret
}

// Booleans (6.3)

// N.B., `not` is reached without its `boolean?` contract: `non` applies it by
// its top-level name, which gets the value *behind* the contract wrapper
// (#553/#476). Unguarded, `!x` coerced rather than complaining, so a `pred?`
// answering a non-boolean made `(non pred?)` quietly answer #f -- where
// `(not 5)` has always reported the mistake. `source` is set explicitly so
// the blame reads `(not)` rather than this function's own name (#683).
export function prelude_not(x: L.Value): boolean {
  if (typeof x !== 'boolean') {
    throw new L.ScamperError(
      'Runtime',
      'not: expected a boolean',
      undefined,
      undefined,
      'not',
    )
  }
  return !x
}

export function prelude_booleanQ(x: L.Value): boolean {
  return typeof x === 'boolean'
}

// From Clojure. With no truthiness, these ask whether `x` *is* the boolean,
// so any non-boolean answers #f from both (#772).

export function prelude_trueQ(x: L.Value): boolean {
  return x === true
}

export function prelude_falseQ(x: L.Value): boolean {
  return x === false
}

// From racket/base

export function prelude_nand(...xs: boolean[]): boolean {
  return !xs.reduce((a, b) => a && b, true)
}

export function prelude_nor(...xs: boolean[]): boolean {
  return !xs.reduce((a, b) => a || b, false)
}

export function prelude_implies(x: boolean, y: boolean): boolean {
  return !x || y
}

export function prelude_xor(x: boolean, y: boolean): boolean {
  return (x && !y) || (!x && y)
}

// Pairs and Lists (6.4)

// NOTE: like Clojure, we distinguish between pairs and lists (cons).

export function prelude_pairQ(x: L.Value): boolean {
  return L.isPair(x)
}

export function prelude_cons(x: L.Value, y: L.Value): L.Value {
  return L.mkCons(x, y)
}

export function prelude_pair(x: L.Value, y: L.Value): L.Value {
  return L.mkPair(x, y)
}

export function prelude_car(x: L.Value): L.Value {
  // The contract is `(or/p pair? nonempty-list?)`, so what arrives is one or
  // the other and these guards narrow it. The casts this replaces reached for
  // `.fst`/`.head` on an `any`, which typed the answer as `any` in turn.
  if (L.isPair(x)) {
    return x.fst
  } else if (L.isStructKind<L.Cons>(x, 'cons')) {
    return x.head
  } else {
    throw new L.ScamperError('Runtime', 'car: expected a pair or a non-empty list')
  }
}

export function prelude_cdr(x: L.Value): L.Value {
  if (L.isPair(x)) {
    return x.snd
  } else if (L.isStructKind<L.Cons>(x, 'cons')) {
    return x.tail
  } else {
    throw new L.ScamperError('Runtime', 'cdr: expected a pair or a non-empty list')
  }
}

// N.B., the c[ad]+r accessor family (caar, cadr, ..., cddddr) is defined in
// prelude.scm as ordinary Scheme compositions over car/cdr, so it inherits
// their (or/p pair? nonempty-list?) contract checks rather than leaking a raw
// JS TypeError on a bad argument.

// N.B., the natives behind map, andmap and ormap's walk over several lists at
// once (#787), each taking the walk's list of lists. They are uncontracted, as
// their bindings in prelude.scm are undocumented, so these guards are what a
// direct call meets instead of a TypeError.

/** @returns `lsts` as an array, raising in `who`'s name unless it is a list of lists. */
function listsOf(lsts: L.Value, who: string): L.List[] {
  if (L.isList(lsts)) {
    const ls = L.listToVector(lsts)
    if (ls.every((l) => L.isList(l))) { return ls }
  }
  throw new L.ScamperError('Runtime', `${who}: expected a list of lists`)
}

/** @returns `l`'s first cell, raising in `who`'s name if `l` is empty. */
function firstCell(l: L.List, who: string): L.Cons {
  if (l === null) {
    throw new L.ScamperError('Runtime', `${who}: expected only non-empty lists`)
  }
  return l
}

/** @returns the first element of each list in `lsts`. */
export function prelude_listsCars(lsts: L.Value): L.List {
  return L.vectorToList(listsOf(lsts, 'lists-cars').map((l) => firstCell(l, 'lists-cars').head))
}

/** @returns each list in `lsts` without its first element. */
export function prelude_listsCdrs(lsts: L.Value): L.List {
  return L.vectorToList(listsOf(lsts, 'lists-cdrs').map((l) => firstCell(l, 'lists-cdrs').tail))
}

/**
 * @returns whether the walk over `lsts` has no next element to take: some
 *          list is empty, or there are no lists at all, which is what makes
 *          `(map f)` total.
 */
export function prelude_listsDone(lsts: L.Value): boolean {
  const ls = listsOf(lsts, 'lists-done?')
  return ls.length === 0 || ls.some((l) => l === null)
}

// N.B., set-car! and set-cdr! are unimplemented since we only implement the
// pure, functional subset of Scheme.

export function prelude_nullQ(x: L.Value): boolean {
  return x === null
}

export function prelude_listQ(x: L.Value): boolean {
  return L.isList(x)
}

export function prelude_nonemptyListQ(x: L.Value): boolean {
  return prelude_listQ(x) && x !== null
}

export function prelude_list(...xs: L.Value[]): L.List {
  let ret: L.List = null
  for (let i = xs.length - 1; i >= 0; i--) {
    ret = L.mkCons(xs[i], ret)
  }
  return ret
}

export function prelude_makeList(n: L.Value, fill: L.Value): L.List {
  // The contract is `nonnegative-integer?`; this re-narrows it for the raw
  // `js-var` path (#553, #675). Unchecked, a negative `n` failed the loop test
  // immediately and answered the empty list.
  if (!prelude_nonnegativeIntegerQ(n)) {
    throw new L.ScamperError('Runtime', 'make-list: expected a nonnegative integer')
  }
  let ret = null
  for (let i = 0; i < n; i++) {
    ret = L.mkCons(fill, ret)
  }
  return ret
}

export function prelude_length(l: L.Value): number {
  // The contract is `list?`, so what arrives is a list and this re-narrows it
  // for the library-internal calls that reach the native without the contract
  // (#553) -- `sort` is one. Unchecked, `(length 5)` walked off the end of a
  // non-list and raised a raw Javascript TypeError.
  if (!L.isList(l)) {
    throw new L.ScamperError('Runtime', 'length: expected a list')
  }
  let len = 0
  let cur: L.List = l
  while (cur !== null) {
    len += 1
    cur = cur.tail
  }
  return len
}

function appendOne_(l1: L.List, l2: L.List): L.List {
  if (l1 === null) {
    return l2
  } else {
    const head = L.mkCons(l1.head, null)
    let last: L.List = head
    let cur = l1.tail
    while (cur !== null) {
      last.tail = L.mkCons(cur.head, null)
      last = last.tail
      cur = cur.tail
    }
    last.tail = l2
    return head
  }
}

export function prelude_append(...ls: L.Value[]): L.List {
  let ret: L.List = null
  for (const rest of ls) {
    // As length: `sort-merge` names `append` at top level, so the `list?`
    // contract never runs on that call (#553).
    if (!L.isList(rest)) {
      throw new L.ScamperError('Runtime', 'append: expected lists')
    }
    ret = appendOne_(ret, rest)
  }
  return ret
}

export function prelude_reverse(l: L.Value): L.List {
  // As length: the contract says `list?` and this re-narrows it (#553).
  if (!L.isList(l)) {
    throw new L.ScamperError('Runtime', 'reverse: expected a list')
  }
  const queue = []
  let cur: L.List = l
  while (cur !== null) {
    queue.push(cur)
    cur = cur.tail
  }
  queue.reverse()
  let ret = null
  while (queue.length > 0) {
    const next = L.popRequired(queue, 'the list being built')
    ret = L.mkCons(next.head, ret)
  }
  return ret
}

/**
 * Backs both `list-tail` and `list-drop`, which src/lib/prelude.scm binds to
 * this one native: `list-drop`'s docstring calls itself an alias of
 * `list-tail`, and one implementation is what makes that true rather than
 * merely true today. They were two natives, and #553 guarded only one of them,
 * so the same wrong call answered differently under each name (#649).
 */
export function prelude_listTail(l: L.Value, k: L.Value): L.List {
  // As list-take (#553): `sort` names `list-drop` at top level, so the
  // `list?`/`integer?` contract never runs on that call.
  if (!L.isList(l)) {
    throw new L.ScamperError('Runtime', 'list-tail: expected a list')
  }
  if (!L.isNumber(k) || !Number.isInteger(k)) {
    throw new L.ScamperError('Runtime', 'list-tail: expected an integer')
  }
  let cur: L.List = l
  let n = k
  while (cur !== null && n > 0) {
    cur = cur.tail
    n -= 1
  }
  if (n !== 0) {
    // N.B., names no procedure itself, since it may be either of the two.
    throw new L.ScamperError(
      'Runtime',
      `index ${MessageRenderer.render(k)} out of bounds of list`,
    )
  }
  return cur
}

export function prelude_listTake(l: L.Value, k: L.Value): L.List {
  // The contract is `list?` and `integer?`; this re-narrows both for the
  // library-internal calls that skip it (#553) -- `sort` takes and drops on
  // every merge step.
  if (!L.isList(l)) {
    throw new L.ScamperError('Runtime', 'list-take: expected a list')
  }
  if (!L.isNumber(k) || !Number.isInteger(k)) {
    throw new L.ScamperError('Runtime', 'list-take: expected an integer')
  }
  const elts = []
  let cur: L.List = l
  let n = k
  // N.B., push in reverse order so we built the list right-to-left
  while (cur !== null && n > 0) {
    elts.push(cur.head)
    cur = cur.tail
    n -= 1
  }
  if (n !== 0) {
    throw new L.ScamperError(
      'Runtime',
      `list-take: index ${MessageRenderer.render(k)} out of bounds of list`,
    )
  }
  let ret: L.List = null
  for (let i = elts.length - 1; i >= 0; i--) {
    ret = L.mkCons(elts[i], ret)
  }
  return ret
}

export function prelude_listRef(l: L.List, n: number): L.Value {
  // Guarded before the walk because the walk cannot see it: `i > 0` is false
  // from the first step when `n` is negative, so it stopped on the head and
  // `(list-ref (list 1 2 3) -1)` answered 1 (#678).
  if (n < 0) {
    throw new L.ScamperError(
      'Runtime',
      `list-ref: index ${MessageRenderer.render(n)} out of bounds of list`,
    )
  }
  let i = n
  while (l !== null && i > 0) {
    l = l.tail
    i -= 1
  }
  if (l === null) {
    throw new L.ScamperError(
      'Runtime',
      `list-ref: index ${MessageRenderer.render(n)} out of bounds of list`,
    )
  } else {
    return l.head
  }
}

// N.B., list-set! is unimplemented since it is effectful.

// N.B., association list operations implemented below.
//   (memq obj list)
//   (memv obj list)
//   (member obj list compare)
//   (assq obj alist)
//   (assv obj alist)
//   (assoc obj alist)
//   (assoc obj alist compare)

// N.B., no need for list-copy since we have immutable lists.
//   (list-copy obj)

// Other list functions

// N.B., the value comes first, matching R7RS's member/assoc family --
// `(member obj list)`, `(assoc obj alist)` -- rather than the data-first order
// the accessors use (#103).
export function prelude_indexOf(v: L.Value, l: L.List): number {
  let i = 0
  while (l !== null) {
    if (L.equals(l.head, v)) {
      return i
    }
    l = l.tail
    i += 1
  }
  return -1
}

export function prelude_memberQ(v: L.Value, l: L.List): boolean {
  return prelude_indexOf(v, l) !== -1
}

export function prelude_assocKey(v: L.Value, l: L.List): boolean {
  while (l !== null) {
    if (L.equals((l.head as L.Pair).fst, v)) {
      return true
    }
    l = l.tail
  }
  return false
}

export function prelude_assocRef(v: L.Value, l: L.List): L.Value {
  while (l !== null) {
    if (L.equals((l.head as L.Pair).fst, v)) {
      return (l.head as L.Pair).snd
    }
    l = l.tail
  }
  throw new L.ScamperError(
    'Runtime',
    `assoc-ref: key ${MessageRenderer.render(v)} not found in association list`,
  )
}

export function prelude_assocSet(k: L.Value, v: L.Value, l: L.List): L.List {
  const front = []
  // TODO: implement me—this isn't the right implementation!
  while (l !== null) {
    const entry = l.head as L.Pair
    if (L.equals(entry.fst, k)) {
      front.push(L.mkPair(k, v))
      let ret = l.tail
      for (let i = front.length - 1; i >= 0; i--) {
        ret = L.mkCons(front[i], ret)
      }
      return ret
    } else {
      front.push(l.head)
      l = l.tail
    }
  }
  return L.vectorToList(front.concat([L.mkPair(k, v)]))
}

// Symbols (6.5)

// TODO: implement:
//   (symbol? obj)
//   (symbol=? sym1 ... symk)
//   (symbol->string sym)
//   (string->symbol str)
//
// ...but we don't implement symbols, will we?

// Characters (6.6)

export function prelude_charQ(x: L.Value): boolean {
  return L.isChar(x)
}

/**
 * Whether every adjacent pair of `xs` satisfies `f` -- the shape every
 * comparison procedure in this library has, numeric, character, and string
 * alike. Fewer than two arguments is vacuously true here, since there is no
 * pair to fail, but no comparison can be *called* that way: each declares two
 * arguments before its rest parameter, so its contract rejects a short call
 * before this runs (#648).
 */
function pairwiseSatisfies<T>(f: (a: T, b: T) => boolean, xs: T[]): boolean {
  if (xs.length <= 1) {
    return true
  } else {
    for (let i = 0; i < xs.length - 1; i++) {
      if (!f(xs[i], xs[i + 1])) {
        return false
      }
    }
    return true
  }
}

export const prelude_charCompareFns: Record<string, (...args: L.Value[]) => boolean> = {}

function mkCharCompareFn(
  name: string,
  f: (a: string, b: string) => boolean,
): void {
  const fn = function (...args: L.Value[]) {
    return pairwiseSatisfies(
      (a, b) => f((a as L.Char).value, (b as L.Char).value),
      args,
    )
  }
  L.nameFn(name, fn)
  prelude_charCompareFns[`prelude_${name}`] = fn
}

mkCharCompareFn('char=?', (a, b) => a === b)
mkCharCompareFn('char<?', (a, b) => a < b)
mkCharCompareFn('char>?', (a, b) => a > b)
mkCharCompareFn('char<=?', (a, b) => a <= b)
mkCharCompareFn('char>=?', (a, b) => a >= b)
mkCharCompareFn('char-ci=?', (a, b) => a.toLowerCase() === b.toLowerCase())
mkCharCompareFn('char-ci<?', (a, b) => a.toLowerCase() < b.toLowerCase())
mkCharCompareFn('char-ci>?', (a, b) => a.toLowerCase() > b.toLowerCase())
mkCharCompareFn('char-ci<=?', (a, b) => a.toLowerCase() <= b.toLowerCase())
mkCharCompareFn('char-ci>=?', (a, b) => a.toLowerCase() >= b.toLowerCase())

export const prelude_charPredicateFns: Record<string, (x: L.Char) => boolean> = {}

function mkCharPredicatePrim(name: string, f: (a: string) => boolean): void {
  const fn = function (x: L.Char) {
    return f(x.value)
  }
  L.nameFn(name, fn)
  prelude_charPredicateFns[`prelude_${name}`] = fn
}

mkCharPredicatePrim('char-alphabetic?', (a) => /\p{L}/gu.test(a))
mkCharPredicatePrim('char-numeric?', (a) => /\p{N}/gu.test(a))
mkCharPredicatePrim('char-whitespace?', (a) => /\p{Z}/gu.test(a))
mkCharPredicatePrim('char-upper-case?', (a) => /\p{Lu}/gu.test(a))
mkCharPredicatePrim('char-lower-case?', (a) => /\p{Ll}/gu.test(a))

export function prelude_digitalValue(c: L.Char): number {
  const n = parseInt(c.value, 10)
  if (isNaN(n)) {
    throw new L.ScamperError(
      'Runtime',
      `digit-value: ${MessageRenderer.render(c)} is not a decimal digit`,
    )
  } else {
    return n
  }
}

export function prelude_charToInteger(c: L.Char): number {
  // A Char always holds exactly one code point, so index 0 is always there;
  // `codePointAt` is nullable for the general case of an out-of-range index.
  const code = c.value.codePointAt(0)
  if (code === undefined) {
    throw new L.ICE('prelude_charToInteger', 'a character with no code point')
  }
  return code
}

export function prelude_integerToChar(n: number): L.Char {
  // Unicode's code space runs from 0 to 0x10FFFF, and `String.fromCodePoint`
  // raises a raw Javascript RangeError outside it, which reached the student
  // as "Unexpected error in Javascript function call" (#644). The `integer?`
  // contract cannot see this -- -1 is an integer -- so the check belongs here,
  // in the style string-ref, vector-ref and list-ref share.
  if (n < 0 || n > 0x10ffff) {
    throw new L.ScamperError(
      'Runtime',
      `integer->char: code point ${MessageRenderer.render(n)} out of bounds of Unicode`,
    )
  }
  return L.mkChar(String.fromCodePoint(n))
}

/**
 * `c` case-mapped by `f`, or `c` unchanged when that mapping is not a single
 * code point. Unicode's case mappings are not all one-to-one -- `ß` upcases to
 * `SS` -- and a char holds exactly one code point (#646), so a longer mapping
 * has no character to return. R7RS 6.6 asks for this, requiring the mappings
 * to be one-to-one for exactly the same reason.
 */
function caseMap(c: L.Char, f: (v: string) => string): L.Char {
  const mapped = f(c.value)
  // eslint-disable-next-line @typescript-eslint/no-misused-spread -- code points are exactly the unit wanted here
  return [...mapped].length === 1 ? L.mkChar(mapped) : c
}

export function prelude_charUpcase(c: L.Char): L.Char {
  return caseMap(c, (v) => v.toUpperCase())
}

export function prelude_charDowncase(c: L.Char): L.Char {
  return caseMap(c, (v) => v.toLowerCase())
}

// N.B., "folding" in Unicode returns a character to a "canonical" form, suitable for
// comparison in a "case-insensitive" manner. toLowerCase is Unicode aware, so maybe
// this implementation works. But... yea, maybe not!
//
// See: https://unicode.org/reports/tr18/#General_Category_Property
export function prelude_charFoldcase(c: L.Char): L.Char {
  return caseMap(c, (v) => v.toLowerCase())
}

// Strings (6.7)

export function prelude_stringQ(x: L.Value): boolean {
  return typeof x === 'string'
}

// N.B., we don't implement the (make-string k) variant because our strings are
// immutable, so having an "empty" string of size k does not make sense.
export function prelude_makeString(k: L.Value, c: L.Char): string {
  // The contract is `nonnegative-integer?`; this re-narrows it for the raw
  // `js-var` path (#553, #675). Unchecked, a negative `k` reached
  // `String.prototype.repeat`, which leaked "RangeError: Invalid count value"
  // to the student in the host's own words.
  if (!prelude_nonnegativeIntegerQ(k)) {
    throw new L.ScamperError('Runtime', 'make-string: expected a nonnegative integer')
  }
  return c.value.repeat(k)
}

export function prelude_string(...cs: L.Char[]): string {
  return cs.map((e) => e.value).join('')
}

export function prelude_stringLength(s: string): number {
  return s.length
}

export function prelude_stringRef(s: string, i: number): L.Char {
  if (i < 0 || i >= s.length) {
    throw new L.ScamperError(
      'Runtime',
      `string-ref: index ${MessageRenderer.render(i)} out of bounds of string`,
    )
  }
  return L.mkChar(s[i])
}

// N.B., string-set! is unimplemented since it is effectful.

export const prelude_stringCompareFns: Record<string, (...args: string[]) => boolean> = {}

function mkStringCompareFn(
  name: string,
  f: (a: string, b: string) => boolean,
): void {
  const fn = function (...args: string[]) {
    return pairwiseSatisfies((a, b) => f(a, b), args)
  }
  L.nameFn(name, fn)
  prelude_stringCompareFns[`prelude_${name}`] = fn
}

mkStringCompareFn('string=?', (a, b) => a === b)
mkStringCompareFn('string<?', (a, b) => a < b)
mkStringCompareFn('string>?', (a, b) => a > b)
mkStringCompareFn('string<=?', (a, b) => a <= b)
mkStringCompareFn('string>=?', (a, b) => a >= b)
mkStringCompareFn('string-ci=?', (a, b) => a.toLowerCase() === b.toLowerCase())
mkStringCompareFn('string-ci<?', (a, b) => a.toLowerCase() < b.toLowerCase())
mkStringCompareFn('string-ci>?', (a, b) => a.toLowerCase() > b.toLowerCase())
mkStringCompareFn('string-ci<=?', (a, b) => a.toLowerCase() <= b.toLowerCase())
mkStringCompareFn('string-ci>=?', (a, b) => a.toLowerCase() >= b.toLowerCase())

export function prelude_stringUpcase(s: string): string {
  return s.toUpperCase()
}

export function prelude_stringDowncase(s: string): string {
  return s.toLowerCase()
}

export function prelude_stringFoldcase(s: string): string {
  return s.toLowerCase()
}

// A word for titlecasing: letters, digits, marks and connector punctuation,
// which may hold an apostrophe *between* those. So "y2k", "don't" and
// "foo_bar" are each one word, while a hyphen or a space ends one.
//
// `\p{Pc}` rather than a bare `_` because UAX#29 Table 3 defines
// Word_Break=ExtendNumLet as exactly General_Category=Connector_Punctuation,
// and WB13a/WB13b make it a word joiner -- so all ten of those characters
// join, not just the one anybody types.
const TITLECASE_WORD =
  /[\p{L}\p{N}\p{M}\p{Pc}]+(?:['’][\p{L}\p{N}\p{M}\p{Pc}]+)*/gu

/**
 * Titlecases each word of `s`, as Racket's `string-titlecase` does: the first
 * *cased* character of a word is upper-cased and the rest lower-cased, so a
 * leading digit does not use up the capital ("y2k" is "Y2k").
 */
export function prelude_stringTitlecase(s: string): string {
  return s.replace(TITLECASE_WORD, (w) => {
    // `exec` rather than `search` so the match is the whole code point: a
    // cased character outside the BMP is two UTF-16 units, and upper-casing
    // the first of them alone would leave it as it was.
    const cased = /\p{Cased}/u.exec(w)
    if (cased === null) {
      return w.toLowerCase()
    }
    const [c] = cased
    return (
      w.slice(0, cased.index).toLowerCase() +
      c.toUpperCase() +
      w.slice(cased.index + c.length).toLowerCase()
    )
  })
}

/** @param end where the substring ends; the end of `s` when left out. */
export function prelude_substring(s: string, start: number, end?: number): string {
  // R7RS 6.7 requires 0 <= start <= end <= (string-length s) and calls
  // anything else an error; `String.prototype.substring` honours none of it.
  // It clamps an index past the end, and it *swaps* the two when start > end,
  // so `(substring "hello" 3 1)` answered "el" -- a miscomputed pair of
  // indices produced a plausible string rather than saying anything (#645).
  // Reported in the style string-ref, vector-ref and list-ref share.
  const stop = end ?? s.length
  if (start < 0 || start > s.length) {
    throw new L.ScamperError(
      'Runtime',
      `substring: start index ${MessageRenderer.render(start)} out of bounds of string`,
    )
  }
  if (stop < 0 || stop > s.length) {
    throw new L.ScamperError(
      'Runtime',
      `substring: end index ${MessageRenderer.render(stop)} out of bounds of string`,
    )
  }
  if (start > stop) {
    throw new L.ScamperError(
      'Runtime',
      `substring: start index ${MessageRenderer.render(start)} is greater than end index ${MessageRenderer.render(stop)}`,
    )
  }
  return s.substring(start, stop)
}

export function prelude_stringAppend(...args: string[]): string {
  return args.join('')
}

// TODO: stringToList has a 3-argument version, too, that specifies
// a substring of s to turn into a list.
export function prelude_stringToList(s: L.Value): L.List {
  // The contract is `string?`; this re-narrows it for `string-map`, which
  // names this one at top level and so skips the contract (#553). Unchecked,
  // `(string->list 5)` read `.length` off a number and answered null.
  if (!L.isString(s)) {
    throw new L.ScamperError('Runtime', 'string->list: expected a string')
  }
  let ret = null
  for (let i = s.length - 1; i >= 0; i--) {
    ret = L.mkCons(L.mkChar(s[i]), ret)
  }
  return ret
}

export function prelude_listToString(l: L.List): string {
  let ret = ''
  while (l !== null) {
    if (!L.isChar(l.head)) {
      throw new L.ScamperError(
        'Runtime',
        `list->string: list contains non-character element: ${MessageRenderer.render(l.head)}`,
      )
    }
    ret += l.head.value
    l = l.tail
  }
  return ret
}

export function prelude_stringToVector(s: string): L.Char[] {
  const ret = []
  // N.B., indexed rather than `for..of`: iterating a string walks it by code
  // point, and a Scamper char is a UTF-16 unit, which is what `string-ref` and
  // `string-length` also count.
  // eslint-disable-next-line @typescript-eslint/prefer-for-of
  for (let i = 0; i < s.length; i++) {
    ret.push(L.mkChar(s[i]))
  }
  return ret
}

export function prelude_vectorToString(v: L.Char[]): string {
  let ret = ''
  for (const c of v) {
    ret += c.value
  }
  return ret
}

// N.B., the following functions:
//
//   (string-copy string)
//   (string-copy string start)
//   (string-copy string start end)
//
// and string-copy! and string-fill! are unimplemented since they don't make
// sense in an immutable context.

// Additional functions from racket/string.

export function prelude_stringContains(s: string, sub: string): boolean {
  return s.includes(sub)
}

/**
 * Splits `s` on `sep`, trimming one occurrence of `sep` from each end of `s`
 * first, as Racket's `string-split` does: a separator that begins or ends the
 * string does not contribute an empty piece, and a string that is nothing but
 * the separator splits into no pieces at all. Only one occurrence goes from
 * each end, so "00110011" split on "1" still ends in an empty piece. An empty
 * `sep` is trimmed from neither end and left to `String.prototype.split`.
 * @returns the pieces of `s`, in order.
 */
function splitString(s: string, sep: string): string[] {
  if (sep === '') {
    return s.split(sep)
  }
  // Both ends are measured against `s`, so that a separator overlapping itself
  // -- "aa" in "aaa" -- cannot be trimmed twice out of the same characters.
  const start = s.startsWith(sep) ? sep.length : 0
  const end = s.endsWith(sep) ? Math.max(start, s.length - sep.length) : s.length
  const trimmed = s.slice(start, end)
  return trimmed === '' ? [] : trimmed.split(sep)
}

export function prelude_stringSplit(s: string, sep: string): L.List {
  const splits = splitString(s, sep)
  let ret = null
  for (let i = splits.length - 1; i >= 0; i--) {
    ret = L.mkCons(splits[i], ret)
  }
  return ret
}

export function prelude_stringSplitVector(s: string, sep: string): string[] {
  return splitString(s, sep)
}

// Vectors (6.8)

export function prelude_vectorQ(x: L.Value): boolean {
  return L.isArray(x)
}

export function prelude_vector(...xs: L.Value[]): L.Value[] {
  return xs
}

export function prelude_makeVector(n: L.Value, fill: L.Value): L.Value[] {
  // The contract is `nonnegative-integer?`; this re-narrows it for
  // `vector-map`, which names this one at top level (#553). Unchecked,
  // `(make-vector "3" 0)` failed its loop test immediately and answered the
  // empty vector -- and so did `(make-vector -3 0)` (#675). Two branches
  // rather than one, so the two mistakes read differently: `"3"` is not a
  // length at all, where `-3` is a length that cannot exist.
  if (!L.isNumber(n) || !Number.isInteger(n)) {
    throw new L.ScamperError('Runtime', 'make-vector: expected an integer')
  }
  if (n < 0) {
    throw new L.ScamperError('Runtime', 'make-vector: expected a nonnegative integer')
  }
  const ret = []
  for (let i = 0; i < n; i++) {
    ret.push(fill)
  }
  return ret
}

// N.B., the three below each guarded an *index* but never a type, so a string
// answered `.length` and `[i]` just as a vector does: `(vector-length "abc")`
// was 3 and `(vector-ref "abc" 1)` was the character `b`. They looked guarded,
// which is the trap #553 is about -- all three are named at top level by
// `vector-map` and friends, so the `vector?` contract never ran on them.

export function prelude_vectorLength(v: L.Value): number {
  if (!L.isArray(v)) {
    throw new L.ScamperError('Runtime', 'vector-length: expected a vector')
  }
  return v.length
}

export function prelude_vectorRef(v: L.Value, i: L.Value): L.Value {
  if (!L.isArray(v)) {
    throw new L.ScamperError('Runtime', 'vector-ref: expected a vector')
  }
  if (!L.isNumber(i) || !Number.isInteger(i)) {
    throw new L.ScamperError('Runtime', 'vector-ref: expected an integer')
  }
  if (i < 0 || i >= v.length) {
    throw new L.ScamperError(
      'Runtime',
      `vector-ref: index ${MessageRenderer.render(i)} out of bounds of vector`,
    )
  }
  return v[i]
}

export function prelude_vectorSet(v: L.Value, i: L.Value, x: L.Value): void {
  if (!L.isArray(v)) {
    throw new L.ScamperError('Runtime', 'vector-set!: expected a vector')
  }
  if (!L.isNumber(i) || !Number.isInteger(i)) {
    throw new L.ScamperError('Runtime', 'vector-set!: expected an integer')
  }
  if (i < 0 || i >= v.length) {
    throw new L.ScamperError(
      'Runtime',
      `vector-set!: index ${MessageRenderer.render(i)} out of bounds of vector`,
    )
  }
  v[i] = x
}

export function prelude_vectorFill(v: L.Value[], x: L.Value): void {
  for (let i = 0; i < v.length; i++) {
    v[i] = x
  }
}

export function prelude_vectorToList(v: L.Value): L.List {
  // As vector-length: the contract is `vector?` and `vector-filter` skips it
  // (#553). A string answered a list of its characters' *strings*, not chars.
  if (!L.isArray(v)) {
    throw new L.ScamperError('Runtime', 'vector->list: expected a vector')
  }
  let ret = null
  for (let i = v.length - 1; i >= 0; i--) {
    ret = L.mkCons(v[i], ret)
  }
  return ret
}

export function prelude_listToVector(l: L.Value): L.Value[] {
  // The contract is `list?`; `vector-map` and `vector-filter` skip it (#553).
  if (!L.isList(l)) {
    throw new L.ScamperError('Runtime', 'list->vector: expected a list')
  }
  const ret = []
  let cur: L.List = l
  while (cur !== null) {
    ret.push(cur.head)
    cur = cur.tail
  }
  return ret
}

export function prelude_vectorRange(...args: number[]): number[] {
  if (args.length === 0 || args.length > 3) {
    throw new L.ScamperError(
      'Runtime',
      '1, 2, or 3 numbers must be passed to function',
    )
  } else {
    const m = args.length === 1 ? 0 : args[0]
    const n = args.length === 1 ? args[0] : args[1]
    const step = args.length < 3 ? 1 : args[2]
    const arr = []
    // N.B., to prevent the internal infinite loop that would result
    // from having a zero step.
    if (step === 0) {
      throw new L.ScamperError('Runtime', '"step" argument must be non-zero')
    }
    for (let i = m; step > 0 ? i < n : i > n; i += step) {
      arr.push(i)
    }
    return arr
  }
}

export function prelude_vectorAppend(...vecs: L.Value[][]): L.Value[] {
  const arr = []
  for (const vec of vecs) {
    for (const v of vec) {
      arr.push(v)
    }
  }
  return arr
}

export function prelude_vectorCopy(
  v: L.Value,
  start?: L.Value,
  end?: L.Value,
): L.Value[] {
  // As vector-ref and its neighbours: the contract says `vector?` and
  // `integer?`, and a library-internal call skips it (#553), so both are
  // re-narrowed here. An omitted optional arrives as void, i.e. undefined,
  // which is what the two defaults answer.
  if (!L.isArray(v)) {
    throw new L.ScamperError('Runtime', 'vector-copy: expected a vector')
  }
  const from = start === undefined ? 0 : start
  const to = end === undefined ? v.length : end
  if (!L.isNumber(from) || !Number.isInteger(from)) {
    throw new L.ScamperError('Runtime', 'vector-copy: expected an integer')
  }
  if (!L.isNumber(to) || !Number.isInteger(to)) {
    throw new L.ScamperError('Runtime', 'vector-copy: expected an integer')
  }
  // Racket requires 0 <= start <= end <= (vector-length v) and calls anything
  // else an error; `Array.prototype.slice` honours none of it. It clamps an
  // index past the end, and it answers the empty vector when start > end, so
  // a miscomputed pair of indices would produce a plausible vector rather
  // than saying anything -- substring's shape (#645), reported in the words
  // substring, vector-ref and list-ref share.
  if (from < 0 || from > v.length) {
    throw new L.ScamperError(
      'Runtime',
      `vector-copy: start index ${MessageRenderer.render(from)} out of bounds of vector`,
    )
  }
  if (to < 0 || to > v.length) {
    throw new L.ScamperError(
      'Runtime',
      `vector-copy: end index ${MessageRenderer.render(to)} out of bounds of vector`,
    )
  }
  if (from > to) {
    throw new L.ScamperError(
      'Runtime',
      `vector-copy: start index ${MessageRenderer.render(from)} is greater than end index ${MessageRenderer.render(to)}`,
    )
  }
  return v.slice(from, to)
}

// Bytevectors (6.9)

// N.B., bytevector operations are unimplemented because they are inherently effectful.

// Control features (6.10)

export function prelude_procedureQ(x: L.Value): boolean {
  return L.isClosure(x) || L.isJsFunction(x)
}

// TODO: implement:
//   (for-each fn l1 ... lk)
//   (string-for-each fn str1 ... strk)

// TODO: implement:
//   (call-with-current-continuation proc)
//   (call/cc proc)
//   (values obj ...)
//   (call-with-values producer consumer)
//   (dynamic-wind before thunk after)

// Additional control features

// TODO: implement fold/reduce variants for vectors

export function prelude_voidQ(x: L.Value): boolean {
  return x === undefined
}

export function prelude_range(...args: number[]): L.List {
  if (args.length === 0 || args.length > 3) {
    throw new L.ScamperError(
      'Runtime',
      '1, 2, or 3 numbers must be passed to function',
    )
  } else {
    const m = args.length === 1 ? 0 : args[0]
    const n = args.length === 1 ? args[0] : args[1]
    const step = args.length < 3 ? 1 : args[2]
    const arr = []
    // N.B., to prevent the internal infinite loop that would result
    // from having a zero step.
    if (step === 0) {
      throw new L.ScamperError('Runtime', '"step" argument must be non-zero')
    }
    for (let i = m; step > 0 ? i < n : i > n; i += step) {
      arr.push(i)
    }
    return L.vectorToList(arr)
  }
}

export function prelude_random(n: L.Value): number {
  // The contract is `positive-integer?`; this re-narrows it for the raw
  // `js-var` path (#553, #679). Unchecked, `Math.random()` scaled by a negative
  // `n` answered a negative "random number", and by zero answered `0`, a value
  // the empty range does not contain.
  if (!prelude_positiveIntegerQ(n)) {
    throw new L.ScamperError('Runtime', 'random: expected a positive integer')
  }
  return Math.floor(Math.random() * n)
}

// Exceptions (6.11)

// N.B., exception operations are unimplemented because they are inherently effectful.

// Environments and Evaluation (6.12)

// N.B., platform-specific stuff with no need to be implemented.

// Input andoutput (6.13)

// N.B., in-browser, so can't implement directly without some level of virtualization.

// System interface (6.14)

// N.B., not implemented, all operating system-specific stuff.

// Additional Scamper-specific functions

/**
 * Drops `v`, evaluating to void -- which the web renderers draw as a hidden
 * element, so producing one is the whole of the hiding (#596). It used to hand
 * back that element itself, which showed nothing but left an HTMLElement where
 * the docstring promised `void?`.
 */
export function prelude_ignore(_v: L.Value): void {
  /* nothing to do: the point is to leave no value worth showing */
}

/** The most characters of a value that `probe` prints. */
const MAX_PROBED_LENGTH = 2000

/** Prints `v` to the debug console of the program that is running (#784). */
export function prelude_probe(v: L.Value): L.Value {
  L.currentRun().debug?.(TextRenderer.renderUpTo(MAX_PROBED_LENGTH, v))
  return v
}

/** Whether the page is drawn in dark mode; see {@link isDarkMode}. */
export function prelude_darkModeQ(): boolean {
  return isDarkMode()
}

/**
 * Sets the running fiber's call stack limit. The limit belongs to the Fiber,
 * which a primitive cannot reach, so the depth is thrown out to `applyFn` as a
 * FiberSignal and applied there; the call's value (void) is pushed
 * by that handler, so this function never returns.
 *
 * Validating here rather than there keeps the signal infallible and takes
 * `applyFn`'s ordinary error path, which underlines the student's call site.
 */
export function prelude_setMaximumRecursionDepth(n: number): never {
  if (!Number.isInteger(n) || n < 1 || n > L.MAX_CALL_STACK_DEPTH) {
    throw new L.ScamperError(
      'Runtime',
      `expects a whole number between 1 and ${L.MAX_CALL_STACK_DEPTH.toString()}, but was given ${MessageRenderer.render(n)}`,
    )
  }
  throw new L.FiberSignal((fiber) => {
    fiber.setMaxCallStackDepth(n)
  })
}

export function prelude_stringToWords(s: string): L.List {
  const words = s.split(/\s+/)
  for (let i = 0; i < words.length; i++) {
    words[i] = words[i].replace(/[.,;?:!]$/, '')
  }
  return L.vectorToList(words.filter((w) => w.length > 0))
}

interface Ref extends L.Struct {
  [L.structKind]: 'ref'
  value: L.Value
}

export function prelude_ref(v: L.Value): Ref {
  return {
    [L.scamperTag]: 'struct',
    [L.structKind]: 'ref',
    value: v,
  }
}

export function prelude_isRef(v: L.Value): boolean {
  return L.isStructKind(v, 'ref')
}

export function prelude_deref(r: Ref): L.Value {
  return r.value
}

export function prelude_refSet(r: Ref, v: L.Value): void {
  r.value = v
}

// Maps (the `{...}` literal, issue #103)
//
// A map is the plain Javascript object a `{k1 v1 ...}` literal builds (see
// ##mkObj## in src/js/runtime): string keys, arbitrary values. These operations
// are *functional* -- hash-set and hash-remove return a new map and leave the
// original alone -- which is both what the rest of the library does and what
// makes them safe to use in a reduction trace.
//
// N.B., deliberately not SRFI-69/125 `hash-table-*`: those tables are mutable,
// opaque, and carry their own hash function and equality predicate, so they
// would not operate on what `{...}` produces. (R7RS-small has no hash tables at
// all.) The shape here follows Racket's functional hash interface instead.
//
// `make-hash` is the literal written as a call, for a student who would rather
// not reach for braces (#751). It shares the literal's implementation rather
// than copying it, so the two cannot answer differently.

/**
 * Builds a map from alternating keys and values, exactly as `{k1 v1 ...}`
 * does; `(make-hash)` is the empty map.
 *
 * N.B., the errors come from the shared builder and do not name `make-hash`,
 * unlike `checkKey` below, since a map literal raises them too.
 */
export function prelude_makeHash(...args: L.Value[]): Record<string, L.Value> {
  return L.objFromArgs(args)
}

/** Raises unless `k` is a string, mirroring the map literal's own key rule. */
function checkKey(who: string, k: L.Value): string {
  if (typeof k !== 'string') {
    throw new L.ScamperError(
      'Runtime',
      `${who}: a map key must be a string, received ${MessageRenderer.render(k)}`,
    )
  }
  return k
}

export function prelude_hashQ(v: L.Value): boolean {
  return L.isObj(v)
}

export function prelude_hashRef(h: Record<string, L.Value>, k: L.Value): L.Value {
  const key = checkKey('hash-ref', k)
  if (!Object.prototype.hasOwnProperty.call(h, key)) {
    throw new L.ScamperError('Runtime', `hash-ref: no value for key ${MessageRenderer.render(key)}`)
  }
  return h[key]
}

export function prelude_hashRefOr(
  h: Record<string, L.Value>,
  k: L.Value,
  fallback: L.Value,
): L.Value {
  const key = checkKey('hash-ref-or', k)
  return Object.prototype.hasOwnProperty.call(h, key) ? h[key] : fallback
}

export function prelude_hashHasKeyQ(h: Record<string, L.Value>, k: L.Value): boolean {
  return Object.prototype.hasOwnProperty.call(h, checkKey('hash-has-key?', k))
}

export function prelude_hashSet(
  h: Record<string, L.Value>,
  k: L.Value,
  v: L.Value,
): Record<string, L.Value> {
  return { ...h, [checkKey('hash-set', k)]: v }
}

/**
 * Mutates `h` in place, unlike `hash-set`. Named with the usual `!`, and the
 * counterpart of vector-set!/ref-set!.
 *
 * N.B., a map built by a `{...}` literal is an ordinary Javascript object, so
 * there is nothing to stop this -- but note that a map shared by two bindings
 * is changed for both, which is exactly what `hash-set` avoids.
 */
export function prelude_hashSetBang(
  h: Record<string, L.Value>,
  k: L.Value,
  v: L.Value,
): void {
  L.setKey(h, checkKey('hash-set!', k), v)
}

export function prelude_hashRemove(
  h: Record<string, L.Value>,
  k: L.Value,
): Record<string, L.Value> {
  const key = checkKey('hash-remove', k)
  // Rebuilt rather than copy-then-delete so the result is a fresh plain object
  // either way, and the original is untouched.
  const ret: Record<string, L.Value> = {}
  for (const f of Object.keys(h)) {
    if (f !== key) {
      L.setKey(ret, f, h[f])
    }
  }
  return ret
}

export function prelude_hashCount(h: Record<string, L.Value>): number {
  return Object.keys(h).length
}

export function prelude_hashKeys(h: Record<string, L.Value>): L.List {
  return L.vectorToList(Object.keys(h))
}

export function prelude_hashValues(h: Record<string, L.Value>): L.List {
  return L.vectorToList(Object.keys(h).map((k) => h[k]))
}

export function prelude_hashToList(h: Record<string, L.Value>): L.List {
  return L.vectorToList(Object.keys(h).map((k) => L.mkPair(k, h[k])))
}

export function prelude_listToHash(l: L.List): Record<string, L.Value> {
  const ret: Record<string, L.Value> = {}
  for (const entry of L.listToVector(l)) {
    if (!L.isPair(entry)) {
      throw new L.ScamperError(
        'Runtime',
        `list->hash: expected a list of pairs, but the list contains ${MessageRenderer.render(entry)}`,
      )
    }
    // A later pair wins, matching the map literal's duplicate-key behavior.
    L.setKey(ret, checkKey('list->hash', entry.fst), entry.snd)
  }
  return ret
}

// Additional constants

export const prelude_nullConst = null
export const prelude_piConst = Math.PI
export const prelude_voidConst = undefined

