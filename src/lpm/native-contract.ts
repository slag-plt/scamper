import { ContractSpec, Env, HOLE, JsFunction, NativeCheck, PredSpec, Value } from './lang.js'
import { isClosure, isJsFunction, isList } from './util.js'

/**
 * @returns `spec` as a JS test, or undefined if a name in it does not resolve
 *          to a native. Mirrors prelude's `or/p` and `list-of`, which apply
 *          each predicate as an `if` guard.
 */
function compilePred(
  spec: PredSpec,
  resolve: (name: string) => JsFunction | undefined,
): ((v: Value) => boolean) | undefined {
  if (typeof spec === 'string') {
    const p = resolve(spec)
    if (p === undefined) { return undefined }
    return (v) => {
      const r = p(v)
      // The wrapper's `if` reports a non-boolean, so the check defers to it.
      if (typeof r !== 'boolean') { throw new TypeError('not a boolean') }
      return r
    }
  }
  if ('or' in spec) {
    const ps = spec.or.map((s) => compilePred(s, resolve))
    if (!ps.every((p) => p !== undefined)) { return undefined }
    return (v) => ps.some((p) => p(v))
  }
  const p = compilePred(spec.listOf, resolve)
  if (p === undefined) { return undefined }
  return (v) => {
    if (!isList(v)) { return false }
    for (let l = v; l !== null; l = l.tail) {
      if (!p(l.head)) { return false }
    }
    return true
  }
}

/**
 * Compiles a contract to a native check.
 * @param resolve finds a predicate's native by name
 * @returns the check, or undefined if any predicate is not native
 */
export function compileContract(
  spec: ContractSpec,
  resolve: (name: string) => JsFunction | undefined,
): NativeCheck | undefined {
  const params = spec.params.map((s) => compilePred(s, resolve))
  const optParams = spec.optParams.map((s) => compilePred(s, resolve))
  const rest = spec.restParam === undefined ? undefined : compilePred(spec.restParam, resolve)
  if (
    !params.every((p) => p !== undefined) ||
    !optParams.every((p) => p !== undefined) ||
    (spec.restParam !== undefined && rest === undefined)
  ) {
    return undefined
  }
  const numFixed = params.length
  const numPassed = numFixed + optParams.length
  return (args) => {
    if (args.length < numFixed || (rest === undefined && args.length > numPassed)) {
      return undefined
    }
    try {
      for (let i = 0; i < args.length; i++) {
        const v = args[i]
        // An optional argument that is void was left out, so is not checked.
        const ok =
          i < numFixed ? params[i](v)
          : i < numPassed ? v === undefined || optParams[i - numFixed](v)
          // The length check above means `rest` is defined here.
          // eslint-disable-next-line @typescript-eslint/no-non-null-assertion
          : rest!(v)
        if (!ok) { return undefined }
      }
    } catch {
      // A predicate that throws, or answers a non-boolean: the wrapper reports it.
      return undefined
    }
    // The wrapper passes every optional, void when left out.
    return args.length >= numPassed
      ? args
      : [...args, ...new Array<Value>(numPassed - args.length).fill(undefined)]
  }
}

/**
 * Resolves a contract predicate's name as the wrapper's own body would: in
 * `env`, behind any contract wrapper, as library code sees a top-level name
 * (see VarHandler).
 * @returns the native it names, or undefined if it is not one
 */
export function resolveNative(env: Env, name: string): JsFunction | undefined {
  const r = env.lookup(name)
  if (!r.found || r.slot === HOLE || r.local) { return undefined }
  const v = isClosure(r.slot) && r.slot.contractTarget !== undefined
    ? r.slot.contractTarget
    : r.slot
  return isJsFunction(v) ? v : undefined
}
