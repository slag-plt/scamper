import { ICE, ScamperError } from './error.js'
import { Range, noRange } from './range.js'
import * as L from './lang.js'

///// Predicates /////////////////////////////////////////////////////////////////

export const isNumber = (v: L.Value): v is number => typeof v === 'number'
export const isBoolean = (v: L.Value): v is boolean => typeof v === 'boolean'
export const isString = (v: L.Value): v is string => typeof v === 'string'
export const isNull = (v: L.Value): v is null => v === null
export const isVoid = (v: L.Value): v is undefined => v === undefined
export const isArray = (v: L.Value): v is L.Value[] => Array.isArray(v)
/**
 * Whether `v` carries a runtime tag. Tested with `in` rather than a call to
 * `hasOwnProperty`, which measured slower (#793). No value inherits its tag, so
 * the two agree -- even on a map a student gave the tag's name as a key.
 */
export const isTaggedObject = (v: L.Value): v is L.TaggedObject =>
  v !== null &&
  typeof v === 'object' &&
  L.scamperTag in v
export const isJsFunction = (v: L.Value): v is L.JsFunction =>
  typeof v === 'function'
/**
 * Reads the tag itself rather than calling isTaggedObject: every call tests its
 * callee with this, and a read of its own measured faster than the shared one.
 */
export const isClosure = (v: L.Value): v is L.Closure =>
  typeof v === 'object' &&
  v !== null &&
  (v as Partial<L.TaggedObject>)[L.scamperTag] === 'closure'
export const isFunction = (v: L.Value): v is L.ScamperFn =>
  isJsFunction(v) || isClosure(v)
/**
 * Strips a value's contract wrappers, yielding the value they guard -- for a
 * documented library export, the native or closure the docstring's checks were
 * generated around (see scheme/contract.ts). A value that is not a wrapper is
 * returned as it is.
 *
 * A loop rather than one step: a wrapper around an already-wrapped value is
 * possible (an alias export documented in its own right).
 */
export const behindContracts = (v: L.Value): L.Value => {
  let cur = v
  while (isClosure(cur) && cur.contractTarget !== undefined) {
    cur = cur.contractTarget
  }
  return cur
}
export const isChar = (v: L.Value): v is L.Char =>
  isTaggedObject(v) && v[L.scamperTag] === 'char'
/**
 * A map value: a *plain* Javascript object, i.e. what a `{...}` literal builds
 * (and what JSON-shaped library data looks like). Deliberately excludes every
 * tagged value and every class instance -- an HTMLElement, an Error, a struct,
 * or a Chart.js option bag is not a map and keeps its own handling.
 */
export const isObj = (v: L.Value): v is Record<string, L.Value> =>
  typeof v === 'object' &&
  v !== null &&
  Object.getPrototypeOf(v) === Object.prototype &&
  !isTaggedObject(v)
export const isStruct = (v: L.Value): v is L.Struct =>
  isTaggedObject(v) && v[L.scamperTag] === 'struct'
// N.B., `T` appears only in the return type on purpose: it is how a caller
// says which struct it is testing for -- `isStructKind<Cons>(v, 'cons')` -- so
// that the narrowed value has that struct's fields. The kind string is what
// actually does the checking.
// eslint-disable-next-line @typescript-eslint/no-unnecessary-type-parameters
export const isStructKind = <T extends L.Struct>(
  v: L.Value,
  k: string,
): v is T => isStruct(v) && v[L.structKind] === k

export const isPair = (v: L.Value): v is L.Pair =>
  isStructKind<L.Pair>(v, 'pair')
export const isList = (v: L.Value): v is L.List =>
  v === null || isStructKind<L.Cons>(v, 'cons')

///// Constructors /////////////////////////////////////////////////////////////

// TODO: remove call
export const mkClosure = (
  params: L.Id[],
  code: L.Blk,
  scope: L.Scope | undefined,
  call: (...args: L.Value[]) => L.Value,
  name?: L.Id,
  restParam?: string,
  origin: L.CodeOrigin = 'user',
  home?: L.Env,
  modName?: string,
  provenance?: L.Provenance
  // Omit `home`, `modName` and `provenance` when unset so an ordinary closure
  // keeps the exact shape it had before module-home resolution (only a
  // qualified/private-module closure carries a home), before imported files
  // were named in errors (only a closure from an imported file carries a
  // modName), and before a traced closure was sugared (only a derived form
  // carries a provenance); see Closure.home, Closure.modName and
  // Closure.provenance.
): L.Closure => ({ [L.scamperTag]: 'closure', params, code, scope, call, name, restParam, origin, ...(home !== undefined ? { home } : {}), ...(modName !== undefined ? { modName } : {}), ...(provenance !== undefined ? { provenance } : {}) })
/**
 * @param v the character's value: a string of exactly one code point.
 * @throws ICE if `v` is not one. This is the only place a char is made, so the
 * check is what keeps a char from holding `undefined` and printing as
 * `#\undefined` (#613), or a whole string and printing as `#\SS` (#646).
 */
export const mkChar = (v: string): L.Char => {
  // N.B., the check is not the tautology the signature makes it look like: a
  // caller indexing a string out of range hands us `undefined` at runtime,
  // which is exactly what the type cannot see.
  //
  // Code points, not UTF-16 units: an astral character is one code point in
  // two units, so spreading is what admits it while still turning away a value
  // that is genuinely two characters, like `ß`'s uppercase "SS" (#646).
  // eslint-disable-next-line @typescript-eslint/no-misused-spread -- code points are exactly the unit wanted here
  if (typeof v !== 'string' || [...v].length !== 1) {
    throw new ICE('mkChar', `expected a single code point, received ${v}`)
  }
  return { [L.scamperTag]: 'char', value: v }
}
export const mkStruct = (
  kind: string,
  fields: string[],
  values: L.Value[],
): L.Struct => {
  const ret: L.Struct = { [L.scamperTag]: 'struct', [L.structKind]: kind }
  for (let i = 0; i < fields.length; i++) {
    ret[fields[i]] = values[i]
  }
  return ret
}

export const mkPair = (fst: L.Value, snd: L.Value): L.Pair => ({
  [L.scamperTag]: 'struct',
  [L.structKind]: 'pair',
  fst,
  snd,
})

/**
 * @param tail is taken as a `Value` rather than a `List` because this checks it
 *        itself: the check is what enforces the invariant, so demanding the
 *        narrower type from callers only pushed a cast onto each of them.
 */
export const mkCons = (head: L.Value, tail: L.Value): L.Cons => {
  if (!isList(tail)) {
    throw new ScamperError(
      'Runtime',
      'The second argument to cons should be a list',
    )
  } else {
    return {
      [L.scamperTag]: 'struct',
      [L.structKind]: 'cons',
      head,
      tail,
    }
  }
}

export const mkList = (...values: L.Value[]): L.List => vectorToList(values)

// Op constructors
export const mkLit = (
  value: L.Value,
  range: Range = noRange,
  provenance?: L.Provenance,
): L.Lit => ({
  tag: 'lit',
  value,
  range,
  provenance,
})
export const mkVar = (name: string, range: Range = noRange): L.Var => ({
  tag: 'var',
  name,
  range,
})
export const mkCls = (
  params: string[],
  body: L.Blk,
  name?: string,
  range: Range = noRange,
  restParam?: string,
  provenance?: L.Provenance,
): L.Cls => ({ tag: 'cls', params, body, name, range, restParam, provenance })
export const mkAp = (
  numArgs: number,
  range: Range = noRange,
  provenance?: L.Provenance,
): L.Ap => ({
  tag: 'ap',
  numArgs,
  range,
  provenance,
})
export const mkMatch = (
  branches: [L.Pat, L.Blk][],
  range: Range = noRange,
  idx = 0,
): L.Match => ({ tag: 'match', branches, range, idx })
export const mkLet = (
  bindings: { pat: L.Pat; value: L.Blk; failMsg?: string }[],
  body: L.Blk,
  range: Range = noRange,
  idx = 0,
  provenance?: L.Provenance,
): L.Let => ({ tag: 'let', bindings, body, range, idx, provenance })

/**
 * @returns the names of the scope a `let` makes: every binding's pattern
 *   variables, in order. Worked out once when the program is loaded (see
 *   resolve.ts), and again on each run of a `let` nothing loaded.
 */
export const letScopeNames = (op: L.Let): readonly string[] =>
  op.scopeNames ?? op.bindings.flatMap((b) => patVars(b.pat))

/** @return the variable names bound by an LPM pattern (recursively). */
export const patVars = (pat: L.Pat): string[] => {
  switch (pat.tag) {
    case 'pvar':
      return [pat.name]
    case 'pctor':
    case 'pvec':
      return pat.args.flatMap(patVars)
    case 'pwild':
    case 'plit':
      return []
  }
}
export const mkIf = (
  thenB: L.Blk,
  elseB: L.Blk,
  range: Range = noRange,
  provenance?: L.Provenance,
): L.If => ({ tag: 'if', thenB, elseB, range, provenance })
export const mkHole = (range: Range = noRange): L.Hole => ({
  tag: 'hole',
  range,
})
export const mkPopScope = (range: Range = noRange): L.PopScope => ({
  tag: 'pop-scope',
  range,
})
export const mkDisp = (expr: L.Blk, range: Range = noRange): L.Disp => ({
  tag: 'disp',
  expr,
  range,
})
export const mkDefine = (
  name: string,
  expr: L.Blk,
  range: Range = noRange,
): L.Define => ({ tag: 'define', name, expr, range })
export const mkImport = (
  name: string,
  kind: 'builtin' | 'file',
  range: Range = noRange,
  alias?: string,
): L.Import => ({
  tag: 'import',
  name,
  kind,
  range,
  ...(alias !== undefined ? { alias } : {}),
})
export const mkStmtExp = (
  expr: L.Blk,
  range: Range = noRange,
): L.StmtExp => ({ tag: 'stmtexp', expr, range })
export const mkExport = (
  names: string[],
  range: Range = noRange,
): L.Export => ({ tag: 'export', names, range })
export const mkApSpread = (range: Range = noRange): L.ApSpread => ({
  tag: 'ap-spread',
  range,
})
export const mkPushHandler = (range: Range = noRange): L.PushHandler => ({
  tag: 'push-handler',
  range,
})
export const mkPopHandler = (range: Range = noRange): L.PopHandler => ({
  tag: 'pop-handler',
  range,
})
export const mkProbe = (fn: L.ProbeFn, range: Range = noRange): L.Probe => ({
  tag: 'probe',
  fn,
  range,
})

// Pattern constructors
export const mkPWild = (range: Range = noRange): L.PWild => ({
  tag: 'pwild',
  range,
})
export const mkPLit = (value: L.Value, range: Range = noRange): L.PLit => ({
  tag: 'plit',
  value,
  range,
})
export const mkPVar = (name: string, range: Range = noRange): L.PVar => ({
  tag: 'pvar',
  name,
  range,
})
export const mkPCtor = (
  name: string,
  args: L.Pat[],
  range: Range = noRange,
): L.PCtor => ({ tag: 'pctor', name, args, range })
export const mkPVec = (
  args: L.Pat[],
  range: Range = noRange,
): L.PVec => ({ tag: 'pvec', args, range })

///// Utility Functions ////////////////////////////////////////////////////////

/**
 * Pattern matches value `v` against pattern `p`, producing a list of bindings
 * if successful, or `undefined` if the match fails.
 * @param v the scrutinee value
 * @param p the pattern value
 * @returns a list of bindings if successful, null if unsuccessful
 */
export function pMatch(v: L.Value, p: L.Pat): [string, L.Value][] | null {
  switch (p.tag) {
    case 'pwild': {
      return []
    }

    case 'plit': {
      if (equals(v, p.value)) {
        return []
      }
      return null
    }

    case 'pvar': {
      return [[p.name, v]]
    }

    case 'pctor': {
      if (isStructKind(v, p.name)) {
        const flds = getFieldsOfStruct(v)
        if (flds.length !== p.args.length) {
          return null
        }
        const bindings: [string, L.Value][] = []
        for (let i = 0; i < flds.length; i++) {
          const pat = p.args[i]
          const val = v[flds[i]]
          const match = pMatch(val, pat)
          if (!match) {
            return null
          }
          bindings.push(...match)
        }
        return bindings
      }
      return null
    }

    case 'pvec': {
      // A vector pattern matches an array of exactly the same length, element
      // by element. A length mismatch is an ordinary failed match (the branch
      // falls through), not an error.
      if (!isArray(v) || v.length !== p.args.length) {
        return null
      }
      const bindings: [string, L.Value][] = []
      for (let i = 0; i < p.args.length; i++) {
        const match = pMatch(v[i], p.args[i])
        if (!match) {
          return null
        }
        bindings.push(...match)
      }
      return bindings
    }
  }
}

/** @return true iff the given field name is a hidden field of a struct. */
export function isHiddenField(fld: string): boolean {
  return fld.startsWith('##') && fld.endsWith('##')
}

/**
 * Removes and returns the top of `stack`, raising an ICE if there is none.
 *
 * Codegen guarantees the operand is there, so an empty stack means the runtime
 * has gone wrong rather than the program -- worth saying loudly rather than
 * carrying an `undefined` forward to fail somewhere unrelated.
 *
 * N.B. the length is what is checked, not the popped value: `undefined` is a
 * perfectly good Scamper value (it is `void`), so a stack really can hold one.
 *
 * @param what names the stack, for the message.
 */
export function popRequired<T>(stack: T[], what: string): T {
  if (stack.length === 0) {
    throw new ICE('popRequired', `${what} was empty`)
  }
  const top = stack[stack.length - 1]
  stack.length -= 1
  return top
}

/**
 * Removes and returns the *front* of `queue`, raising an ICE if there is none.
 * The companion to {@link popRequired}, and empty for the same reason.
 */
export function shiftRequired<T>(queue: T[], what: string): T {
  if (queue.length === 0) {
    throw new ICE('shiftRequired', `${what} was empty`)
  }
  const front = queue[0]
  queue.splice(0, 1)
  return front
}

/** @return a list of the fields of the given struct. */
export function getFieldsOfStruct(s: L.Struct): string[] {
  const ret: string[] = []
  for (const f in s) {
    if (!isHiddenField(f)) {
      ret.push(f)
    }
  }
  return ret
}

/** Mutates a Javascript function to contain a `name` field with that function's name. */
export const nameFn = <T extends (...args: never[]) => unknown>(
  name: string,
  fn: T,
): T => Object.defineProperty(fn, 'name', { value: name })

// N.B., the char-value conversions are actually language specific,
// so there's probably a need to refactor this and all dependent
// code, e.g., printing to the language-specific modules in the future.

export const namedCharValues = new Map([
  ['alarm', String.fromCharCode(7)],
  ['backspace', String.fromCharCode(8)],
  ['delete', String.fromCharCode(127)],
  ['escape', String.fromCharCode(27)],
  ['newline', String.fromCharCode(10)],
  ['null', String.fromCharCode(0)],
  ['return', String.fromCharCode(13)],
  ['space', ' '],
  ['tab', String.fromCharCode(9)],
])

export const charNamedValues = new Map(
  [...namedCharValues.entries()].map(([k, v]) => [v, k]),
)

export function charToName(c: string): string {
  return charNamedValues.get(c) ?? c
}

/** Each character a string literal cannot hold verbatim, paired with the
 *  escape sequence `parseStringLiteral` reads back as that character. The
 *  backslash and the quote would end or reopen the literal; the rest are the
 *  control characters the reader names, which would otherwise print raw. */
const stringLiteralEscapes = new Map([
  ['\\', '\\\\'],
  ['"', '\\"'],
  ['\x07', '\\a'],
  ['\b', '\\b'],
  ['\t', '\\t'],
  ['\n', '\\n'],
  ['\v', '\\v'],
  ['\f', '\\f'],
  ['\r', '\\r'],
  ['\x1b', '\\e'],
])

/** @return `s` with every character that string-literal syntax cannot hold
 *  verbatim replaced by its escape sequence, so that wrapping the result in
 *  quotes yields a literal the reader reads back as `s`. Inverse of the
 *  reader's `parseStringLiteral`. */
export function escapeStringLiteral(s: string): string {
  // Spreading walks the string by code point, which is what is wanted here: an
  // astral character stays one piece and passes through the table untouched,
  // where indexing would split it into surrogates.
  // eslint-disable-next-line @typescript-eslint/no-misused-spread
  return [...s].map((c) => stringLiteralEscapes.get(c) ?? c).join('')
}

/** @return a vector (array) representation of the input list. */
export function listToVector(l: L.List): L.Value[] {
  const ret: L.Value[] = []
  let cur = l
  while (cur !== null) {
    ret.push(cur.head)
    cur = cur.tail
  }
  return ret
}

/** @return a list representation of the input vector (array). */
export function vectorToList(arr: L.Value[]): L.List {
  let ret: L.List = null
  for (let i = arr.length - 1; i >= 0; i--) {
    ret = mkCons(arr[i], ret)
  }
  return ret
}

/** @returns the nth element of the list */
export function listNth(n: number, l: L.List): L.Value {
  if (n < 0) {
    throw new ScamperError(
      'Runtime',
      `Cannot access negative index ${n} in list`,
    )
  }
  let cur = l
  for (let i = 0; i < n; i++) {
    if (cur === null) {
      throw new ScamperError('Runtime', `List index out of bounds: ${n}`)
    }
    cur = cur.tail
  }
  if (cur == null) {
    throw new ScamperError('Runtime', `List index out of bounds: ${n}`)
  } else {
    return cur.head
  }
}

/**
 * Copies `v` as it is right now, so that a later mutation of it cannot change
 * what a copy taken earlier says.
 *
 * For output channels that defer rendering (#750). A channel rendering on the
 * way past -- the CLI's text channel, the embed's HTML one -- is already a
 * snapshot; one that keeps the Value and lets a framework draw it later is
 * holding the live object, so `(vector-set! v 1 1)` rewrote output a statement
 * before it had already printed.
 *
 * Copies the four aggregates a value can be built from -- vectors, lists,
 * structs (`ref` is the mutable one) and maps (`hash` is a map: `hash?` is
 * `isObj`) -- and returns everything else by reference. In particular a `Raw`
 * object is *deliberately* not copied: a canvas or an HTML tag is the element
 * the page is showing, so drawing on it after displaying it keeps updating the
 * screen, as it always has. Data freezes; the DOM stays live. (One element in
 * two places is still one element -- DOMElementRenderer `replaceChildren`s it,
 * so displaying the same canvas twice *moves* it and only the last place
 * updates. That predates this and is not what the exemption is about.)
 *
 * A struct's *hidden* fields are likewise shared rather than copied, and that
 * too is deliberate: `##run##` on a `ReactiveFileChooser` is a live
 * `RunHandle`, and copying it would hand the renderer a handle onto nothing.
 * Only the fields a student can see are snapshotted.
 *
 * @param seen the copies made so far, so shared structure stays shared and a
 *        cycle terminates.
 */
export function snapshot(
  v: L.Value,
  seen: Map<L.Value, L.Value> = new Map<L.Value, L.Value>(),
): L.Value {
  // Every atom is immutable, and so is every function: nothing to copy.
  if (typeof v !== 'object' || v === null) {
    return v
  }
  // Safe as an absence test: only the copies made below are ever stored, and
  // each of them is an object.
  const already = seen.get(v)
  if (already !== undefined) {
    return already
  }
  if (isArray(v)) {
    const copy: L.Value[] = new Array<L.Value>(v.length)
    // Registered before the elements are copied, so a vector holding itself
    // copies to one holding itself rather than recurring forever.
    seen.set(v, copy)
    for (let i = 0; i < v.length; i++) {
      copy[i] = snapshot(v[i], seen)
    }
    return copy
  } else if (isList(v)) {
    // Walked rather than recurred through. A list is a chain of structs one
    // cell deep per element, so the struct branch below would cost a frame per
    // element and overflow the stack on a list the renderers draw without
    // trouble -- they walk it here too (see valueToString).
    //
    // The spine is copied first, with every cell registered, and only then are
    // the heads filled in. Registering the whole spine up front is what makes
    // a cycle back into this list cost nothing: an element pointing at the
    // list finds the copy waiting rather than starting the walk again, which
    // is quadratic and, deep enough, a stack overflow out of `send`.
    const cells: L.Cons[] = []
    let cur: L.List = v
    let tail: L.List = null
    while (cur !== null) {
      // A tail already copied -- a list two values share -- is reused, so the
      // sharing survives into the snapshot instead of becoming two chains.
      const done = seen.get(cur)
      if (done !== undefined) {
        tail = done as L.List
        break
      }
      cells.push(cur)
      cur = cur.tail
    }
    const copies: L.Cons[] = new Array<L.Cons>(cells.length)
    for (let i = cells.length - 1; i >= 0; i--) {
      // Spread for the same reason the struct branch below uses one; `head` is
      // a placeholder until the second pass.
      tail = copies[i] = { ...cells[i], tail }
      seen.set(cells[i], copies[i])
    }
    for (let i = 0; i < cells.length; i++) {
      copies[i].head = snapshot(cells[i].head, seen)
    }
    return tail
  } else if (isStruct(v)) {
    // Spread rather than mkStruct: it carries over the hidden fields (the tag
    // and the kind among them) that `getFieldsOfStruct` hides, and sharing
    // those rather than copying them is the point -- see the docstring.
    const copy: L.Struct = { ...v }
    seen.set(v, copy)
    for (const f of getFieldsOfStruct(v)) {
      copy[f] = snapshot(v[f], seen)
    }
    return copy
  } else if (isObj(v)) {
    const copy: Record<string, L.Value> = {}
    seen.set(v, copy)
    for (const k of Object.keys(v)) {
      copy[k] = snapshot(v[k], seen)
    }
    return copy
  } else {
    return v
  }
}

/** @return true if the two L.Values are structurally equal to each other. */
export function equals(v: L.Value, u: L.Value): boolean {
  // Goes round again only to step from two structs to their `tail`s.
  for (;;) {
    // N.B., performing a strict equality check covers atomic L.Values and pointer
    // equality without the need for excessive identity checks. We reserve the
    // identity checks for our aggregate L.Values.
    if (v === u) {
      return true
    } else if (isArray(v) && isArray(u)) {
      if (v.length !== u.length) {
        return false
      }
      for (let i = 0; i < v.length; i++) {
        if (!equals(v[i], u[i])) {
          return false
        }
      }
      return true
    } else if (isChar(v) && isChar(u)) {
      return v.value === u.value
    } else if (isStruct(v) && isStruct(u)) {
      if (v[L.structKind] !== u[L.structKind]) {
        return false
      }
      const fields = getFieldsOfStruct(v)
      if (fields.length !== getFieldsOfStruct(u).length) {
        return false
      }
      // A `tail` is walked to rather than recurred into, as in `snapshot`:
      // recurring costs a frame per element of a list. Going round cannot last
      // forever: a cycle takes a ref, vector or map to make, and those recur.
      for (const f of fields) {
        if (f !== 'tail' && !equals(v[f], u[f])) {
          return false
        }
      }
      if (!('tail' in v)) {
        return true
      }
      v = v.tail
      u = u.tail
    } else if (isObj(v) && isObj(u)) {
      // Two maps are equal when they have the same keys bound to equal values.
      // Key *order* is not part of a map's identity, so it is not compared.
      // N.B., named again because a closure loses the narrowing of `v` and `u`.
      const vMap = v
      const uMap = u
      const vKeys = Object.keys(vMap)
      if (vKeys.length !== Object.keys(uMap).length) {
        return false
      }
      return vKeys.every(
        (k) => Object.prototype.hasOwnProperty.call(uMap, k) && equals(vMap[k], uMap[k]),
      )
    } else {
      return false
    }
  }
}

/**
 * @returns true if the two L.Values are the *same* value -- reference identity
 * for every aggregate, sameness of the atom itself for every atom. This is what
 * `eqv?` (and so `eq?`) answers.
 *
 * `char` is the one atom Scamper represents as a wrapped object, built afresh at
 * every read and never interned, so identity alone would answer false for two
 * `char=?` characters -- which R7RS forbids. Unwrapping it here is what keeps
 * the whole implementation to one line, and keeps that knowledge beside
 * {@link equals}, which needs exactly the same branch.
 *
 * The invariant is that `eqv(v, u)` implies `equals(v, u)`: `equals` begins with
 * the same `===` and has the same `char` branch, so this predicate only ever
 * refines it. That is why the comparison is `===` rather than `Object.is` --
 * `Object.is(NaN, NaN)` is true while `equals` answers false, which would break
 * the refinement (and disagree with `=`).
 */
export function eqv(v: L.Value, u: L.Value): boolean {
  return v === u || (isChar(v) && isChar(u) && v.value === u.value)
}

/**
 * Builds a map from alternating keys and values -- what a `{k1 v1 ...}`
 * literal and `make-hash` both do, defined once here so the literal and the
 * procedure cannot drift (#751), as {@link objToString} is for the printed
 * form.
 *
 * Raises rather than reporting a blame name: a caller reached through an
 * application already gets `(make-hash) ` from the call site, and naming
 * itself here would say it twice (#685).
 *
 * @param args alternating keys and values; each key must be a string
 */
export function objFromArgs(args: L.Value[]): Record<string, L.Value> {
  if (args.length % 2 !== 0) {
    throw new ScamperError(
      'Runtime',
      `A map requires an even number of arguments (alternating keys and values), received ${args.length.toString()}`,
    )
  }
  const ret: Record<string, L.Value> = {}
  for (let i = 0; i < args.length; i += 2) {
    const key = args[i]
    if (typeof key !== 'string') {
      throw new ScamperError(
        'Runtime',
        `A map key must be a string, received ${typeOf(key)}`,
      )
    }
    if (key === '__proto__') {
      // A plain assignment of `__proto__` runs Object.prototype's setter
      // instead of adding a key, so `{"__proto__" 1}` silently came out as
      // `{}` -- and, given an object value, as something `hash?` said no to.
      // Defined as a data property it is an ordinary key like any other.
      Object.defineProperty(ret, key, {
        value: args[i + 1],
        writable: true,
        enumerable: true,
        configurable: true,
      })
    } else {
      ret[key] = args[i + 1]
    }
  }
  return ret
}

/**
 * @returns the printed form of a map value: the `{"k1" v1 "k2" v2}` literal a
 * student writes (`{}` when empty), so what Scamper prints reads back as the
 * same map (#751) -- so far as its values do, a closure being the usual value
 * that does not. Shared by every backend so the text and web renderings
 * cannot drift.
 */
export function objToString(
  v: Record<string, L.Value>,
  render: (v: L.Value) => string,
): string {
  const entries = Object.keys(v).map(
    (k) => `"${escapeStringLiteral(k)}" ${render(v[k])}`,
  )
  return `{${entries.join(' ')}}`
}

/**
 * The ordinals an error message names an argument's position with. Ten covers
 * every signature the standard library declares today -- canvas-ellipse! is the
 * widest, at ten parameters.
 */
const ordinalWords = [
  'first', 'second', 'third', 'fourth', 'fifth',
  'sixth', 'seventh', 'eighth', 'ninth', 'tenth',
]

/**
 * @param index a zero-based position.
 * @returns the ordinal naming it, e.g. 0 ~> "first". Past the words above this
 *          falls back to a numeric ordinal, whose suffix is only right through
 *          "20th" -- no signature comes near either. Shared with the contract
 *          codegen so a hand-written message and a generated one count
 *          positions the same way (#634); before this, one native said
 *          "position 0" where every contract said "the first".
 */
export function ordinal(index: number): string {
  return ordinalWords[index] ?? `${(index + 1).toString()}th`
}

/**
 * @returns the type of the given value as a string. This names the value in
 * every "..., received ..." error a student sees, so a number that is not a
 * whole one is called a "floating point number" (#606): `(quotient 5.5 2)`
 * reporting "received number" left the reason it was rejected invisible, since
 * an integer is a number too. A whole number stays plain "number" -- naming it
 * would draw a distinction where the value is already what was asked for.
 */
export function typeOf(v: L.Value): string {
  if (isNumber(v)) {
    return Number.isInteger(v) ? 'number' : 'floating point number'
  } else if (isBoolean(v)) {
    return 'boolean'
  } else if (isString(v)) {
    return 'string'
  } else if (isNull(v)) {
    return 'null'
  } else if (isVoid(v)) {
    return 'void'
  } else if (isArray(v)) {
    return 'vector'
  } else if (isJsFunction(v)) {
    return `[Function: ${v.name}]`
  } else if (isClosure(v)) {
    return `[Function: ${v.name ?? '##anonymous##'}]`
  } else if (isChar(v)) {
    return 'char'
  } else if (isPair(v)) {
    return 'pair'
  } else if (isList(v)) {
    return 'list'
  } else if (isStruct(v)) {
    return `[Struct: ${v[L.structKind]}]`
  } else if (isObj(v)) {
    return 'object'
  } else {
    return typeof v
  }
}

/**
 * The dispatch that every *textual* rendering of a value shares: one branch per
 * value shape, with `render` deciding how a value nested inside an aggregate
 * comes out. {@link toString} passes itself; the text renderer passes its own
 * `render`, so a custom renderer still claims a nested value. Written once so
 * the two cannot drift (#545), the same reason {@link objToString} takes a
 * renderer.
 *
 * @param render how to render a value nested inside an aggregate.
 */
export function valueToString(
  v: L.Value,
  render: (v: L.Value) => string,
): string {
  switch (typeof v) {
    case 'boolean':
      return v ? '#t' : '#f'
    case 'number':
      return v.toString()
    case 'string':
      return `"${escapeStringLiteral(v)}"`
    case 'undefined':
      return 'void'
    default:
      if (v === null) {
        return 'null'
      } else if (isArray(v)) {
        return v.length === 0
          ? '(vector)'
          : `(vector ${v.map((x) => render(x)).join(' ')})`
      } else if (isClosure(v)) {
        return `[Function: ${v.name ?? '##anonymous##'}]`
      } else if (isFunction(v)) {
        return `[Function: ${v.name ?? '##anonymous##'}]`
      } else if (isChar(v)) {
        return `#\\${charToName(v.value)}`
      } else if (isList(v)) {
        return `(list ${listToVector(v).map((x) => render(x)).join(' ')})`
      } else if (isPair(v)) {
        return `(pair ${render(v.fst)} ${render(v.snd)})`
      } else if (typeof HTMLElement !== 'undefined' && v instanceof HTMLElement) {
        // N.B., the `typeof` guard is what lets this answer "no" outside the
        // browser, where the global is undeclared rather than merely undefined.
        return '[HTMLElement]'
      } else if (isStruct(v)) {
        const name = v[L.structKind]
        const fields = getFieldsOfStruct(v)
        if (fields.length === 0) {
          return `(${name})`
        } else {
          const args = fields.map((f) => render(v[f])).join(' ')
          return `(${name} ${args})`
        }
      } else if (v instanceof ScamperError) {
        return v.toString()
      } else if (v instanceof ICE) {
        return v.toString()
      } else if (v instanceof Error) {
        return v.toString()
      } else if (isObj(v)) {
        return objToString(v, render)
      } else {
        return `[Blob: ${JSON.stringify(v)}]`
      }
  }
}

/**
 * @return a generic string representation of value v.
 *
 * N.B., a hoisted `function` rather than a `const`: `error.ts` imports this and
 * is imported back, so the cycle must not depend on evaluation order.
 */
export function toString(v: L.Value): string {
  return valueToString(v, toString)
}
