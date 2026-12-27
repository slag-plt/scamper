import * as L from '../../lpm'
import MessageRenderer from '../../lpm/renderers/message.js'

/**
 * Aborts the running fiber, reporting `value` as the answer to a
 * live-evaluation query. Bound to the internal `##report##`; a query wraps its
 * target sub-expression in `(##report## <expr>)`. The thrown ReportError
 * bypasses with-handler in the scheduler and is caught by the query runner,
 * which reads its `value`. The range is unused by the consumer (the queried
 * range is computed separately), so noRange suffices.
 */
export function runtime_report (value: L.Value): L.Value {
  throw new L.ReportError(value, L.noRange)
}

/**
 * Raises a runtime error carrying `msg`. Bound to the internal `##error##`,
 * which expansion and contract insertion inject by reference -- a `cond`
 * fall-through becomes `(##error## "No matching clause in cond")`. It is
 * internal (rather than the prelude's `error`) so a user binding named `error`
 * cannot change what those forms do.
 *
 * A separate function object from prelude_error, not an alias: loading a
 * library names each native after its binding (src/lib/index.ts), so sharing one
 * object would rename the prelude's `error` too.
 *
 * @param blame the procedure whose promise was broken, reported in place of
 *        `error`. A contract check passes the name of the definition it guards,
 *        so a violation reads `(not) expected a boolean ...` rather than naming
 *        the mechanism (#633). Omitted by a raise that has no such owner -- a
 *        `cond` fall-through, and the prelude's own `error` -- which reports
 *        `error`. That default is what keeps the internal `##error##` spelling
 *        out of a student's error even when they have bound `error` themselves;
 *        see test/regressions/internal-name-hygiene.test.ts.
 */
export const runtime_error: L.JsFunction = L.nameFn('error', (msg: L.Value, blame?: L.Value): L.Value => {
  const source = typeof blame === 'string' ? blame : 'error'
  if (typeof msg !== 'string') {
    throw new L.ScamperError(
      'Runtime',
      `expected a string, received ${MessageRenderer.render(msg)}`,
      undefined,
      undefined,
      source,
    )
  }
  throw new L.ScamperError('Runtime', msg, undefined, undefined, source)
})

/**
 * The optional arguments a contract wrapper was called with, as a list: what
 * the wrapper's own rest parameter collected, minus any it has already bound.
 * See scheme/contract.ts.
 */
type OptArgs = L.List

/** @returns `opts` less its first `n` elements, or null if it is shorter. */
function dropOpts (opts: OptArgs, n: number): L.List {
  let curr = opts
  for (let i = 0; i < n && curr !== null; i++) {
    curr = curr.tail
  }
  return curr
}

/**
 * The `i`th optional argument, or void when the caller stopped short of it.
 * Bound to the internal `##optArg##`.
 */
export function runtime_optArg (opts: OptArgs, i: number): L.Value {
  const at = dropOpts(opts, i)
  return at === null ? undefined : at.head
}

/**
 * Whatever follows the first `n` optional arguments -- the value of a
 * signature's rest parameter, since the wrapper's own rest parameter collected
 * the optionals and the rest together. Bound to the internal `##optRest##`.
 */
export function runtime_optRest (opts: OptArgs, n: number): L.List {
  return dropOpts(opts, n)
}

/**
 * Raises the arity error a fixed-arity function would have raised, for a
 * signature whose optional parameters are its last: anything beyond the first
 * `numOpts` optional arguments is one argument too many. Bound to the internal
 * `##checkArity##`.
 * @param numRequired how many parameters the wrapper's own lambda takes, which
 *        the caller supplied before `opts` begins.
 */
export function runtime_checkArity (
  opts: OptArgs, numOpts: number, numRequired: number
): undefined {
  let extra = dropOpts(opts, numOpts)
  if (extra === null) { return undefined }
  let given = numRequired + numOpts
  while (extra !== null) {
    given += 1
    extra = extra.tail
  }
  // Shares its wording with the closure arity check (L.arityMismatchMsg), which
  // is what keeps "argument" singular in both when the ceiling is one -- no
  // library signature has such a ceiling today, so nothing a student sees moves.
  throw new L.ScamperError(
    'Runtime',
    L.arityMismatchMsg('at most', numRequired + numOpts, given))
}

/**
 * Whether `v` is void, i.e. an optional argument the caller left out. Bound to
 * the internal `##voidQ##`, and a separate binding from the prelude's `void?`
 * so a library parameter of that name cannot change what a contract check
 * means.
 */
export function runtime_voidQ (v: L.Value): boolean {
  return v === undefined
}

/**
 * Each of the three functions a `struct` lowers to is named for its Scamper
 * spelling (`point`, `point?`, `point-x`), as every library native is
 * when its library loads.
 *
 * The two that can fail also *report* themselves under that spelling, setting
 * the raised error's source rather than leaving applyFn to choose one. They
 * have no contract wrapper to speak for them, so applyFn would otherwise name
 * the enclosing library frame -- which for a higher-order call is an internal
 * helper the student never wrote (`(map point-x ...)` blamed prelude's `apply`;
 * #633). applyFn fills the source in only when the thrower left it unset, so
 * naming themselves here carries through any depth of library frames.
 *
 * @returns a predicate function for struct types t.
 */
export function runtime_mkPredFn (t: string): (v: L.Value) => boolean {
  return L.markStructFn('predicate', L.nameFn(`${t}?`, (v: L.Value) => {
    return L.isStructKind(v, t)
  }))
}

/**
 * @returns a constructor function for struct type t with the given field names.
 */
export function runtime_mkCtorFn (t: string, fieldNames: string[]): (...args: L.Value[]) => L.Struct {
  return L.markStructFn('constructor', L.nameFn(t, (...args: L.Value[]) => {
    if (args.length !== fieldNames.length) {
      throw new L.ScamperError('Runtime', `Constructor ${t} expects ${fieldNames.length} ${L.argumentNoun(fieldNames.length)}, received ${args.length}`, undefined, undefined, t)
    }
    return L.mkStruct(t, fieldNames, args)
  }))
}

/**
 * @return field accessor function for struct type t and field name f.
 */
export function runtime_mkGetFn (t: string, f: string): (v: L.Value) => L.Value {
  const name = `${t}-${f}`
  return L.markStructFn('accessor', L.nameFn(name, (v: L.Value) => {
    if (L.isStructKind(v, t)) {
      // A program's own struct can share its name with a library's, and not its fields.
      // Those that all objects inherit, such as `constructor`, are not for programs.
      if (!Object.hasOwn(v, f)) {
        throw new L.ScamperError('Runtime', `Accessor expects field ${f} but it is not present in the given struct value`, undefined, undefined, name)
      }
      return v[f]
    } else {
      throw new L.ScamperError('Runtime', `Accessor function expects a ${t}, received ${MessageRenderer.render(v)}`, undefined, undefined, name)
    }
  }))
}

/**
 * Reports an argument that broke a contract, naming `source`, the procedure the
 * contract is for. Bound to the internal `##contractError##`.
 * @param expected e.g. "expected a number as the first argument"
 */
export function runtime_contractError (v: L.Value, expected: string, source: string): never {
  throw new L.ScamperError(
    'Runtime',
    `${expected}, received ${MessageRenderer.render(v)}`,
    undefined,
    undefined,
    source,
  )
}

/**
 * The same for the first of `left`, what remains to be checked of the arguments
 * `all` that a rest parameter collected. Bound to the internal `##restError##`.
 * @param numBefore how many arguments the call has before those in `all`
 * @param expected e.g. "expected a number"
 */
export function runtime_restError (
  all: L.List, left: L.Cons, numBefore: number, expected: string, source: string
): never {
  const index = numBefore + L.listToVector(all).length - L.listToVector(left).length
  return runtime_contractError(
    left.head, `${expected} as the ${L.ordinal(index)} argument`, source)
}

/** Whether `v` is the empty list. Bound to the internal `##nullQ##`. */
export function runtime_nullQ (v: L.Value): boolean {
  return v === null
}

/**
 * Tags `wrapper` -- the checking lambda a docstring's contract lowers to -- with
 * the value it wraps, so the machine can reach that value directly on a call
 * made from library code (see VarHandler). Bound to the internal
 * `##contracted##` and injected by contract insertion; nothing else calls it.
 *
 * @param spec the predicates the wrapper checks, when they can be checked
 *        natively (see L.ContractSpec); absent otherwise.
 * @returns a copy of `wrapper` carrying `target` (and `spec`), or `wrapper`
 *          unchanged when it is not a closure (which contract insertion never
 *          produces).
 */
export function runtime_contracted (
  target: L.Value, wrapper: L.Value, spec?: L.Value
): L.Value {
  if (!L.isClosure(wrapper)) { return wrapper }
  return spec === undefined
    ? { ...wrapper, contractTarget: target }
    // Only contract insertion calls this, and its third argument is always a
    // ContractSpec literal (scheme/contract.ts).
    : { ...wrapper, contractTarget: target, contract: spec as L.ContractSpec }
}

/**
 * @returns #t unconditionally -- the "any" predicate, matching every value.
 */
export function runtime_any (_v: L.Value): boolean {
  return true
}

/**
 * Builds the vector a `[e1 ... ek]` literal denotes. Bound to the internal
 * `##mkVec##` rather than reusing the prelude's `vector` so that a user binding
 * named `vector` cannot change what a vector literal means.
 * @returns a vector of the arguments, in order
 */
export function runtime_mkVec (...args: L.Value[]): L.Value[] {
  return args
}

/**
 * Builds the map (Javascript object) a `{k1 v1 ... kn vn}` literal denotes.
 * Bound to the internal `##mkObj##`; expansion rewrites every map literal into
 * a call to it.
 * @param args alternating keys and values; each key must be a string
 * @returns the object mapping each key to its value
 */
export function runtime_mkObj (...args: L.Value[]): object {
  // The shared builder, so the literal and the `make-hash` a student calls
  // cannot come apart (#751). Its checks only fire here if something calls
  // ##mkObj## directly: the parser already rejects an odd element count.
  return L.objFromArgs(args)
}
