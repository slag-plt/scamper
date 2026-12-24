import * as L from '../lpm/index.js'
import { Unfolding } from '../lpm/raiser.js'
import * as A from './ast.js'
import { lowerExpr } from './codegen.js'
import { expandExpr } from './expansion.js'
import { composedFns } from './raise.js'

// How a call to a library function unfolds in a trace (#434). A trace steps
// over library code, so a call to `map` would otherwise become its result at
// once. A rule gives an expression equal to the call instead, and the machine
// runs that in place of the function (see `applyCall`), so the steps that
// follow are ordinary ones. A call with no rule stays one step.

/** What a rule builds its calls to library functions with. */
interface Calls {
  /** A call to the function that is unfolding. */
  again: (...args: A.Exp[]) => A.Exp
  /** A call to the library function `name`, even if the student redefined it. */
  lib: (name: string, ...args: A.Exp[]) => A.Exp
}

/**
 * Gives an expression equal to a call, or undefined to leave the call as one
 * step. The function's contract has passed, so a rule declares the types that
 * it promises. The expression must call what it was given in the same order as
 * the function does.
 */
type Rule = (calls: Calls, ...args: never[]) => A.Exp | undefined

/** The longest list or vector that unfolds: each step draws all of it. */
export const MAX_UNFOLDED_LENGTH = 100

///// Building expressions /////////////////////////////////////////////////////

const lit = (v: L.Value): A.Exp => A.mkLit(v)

/** The call `(f v1 ... vk)`. */
const call = (f: L.Value, ...vs: L.Value[]): A.Exp =>
  A.mkApp(lit(f), vs.map(lit))

const hide: L.ProbeFn = (frame) => {
  frame.hidden = true
}
const show: L.ProbeFn = (frame) => {
  frame.hidden = false
}

/**
 * @returns `e`, worked out within one step of the trace: it runs as usual, but
 *          nothing is shown until it has a value.
 */
const quietly = (e: A.Exp): A.Exp =>
  A.withProbes(e, { before: [hide], after: [show] })

/**
 * @returns the calls of `f` on the first element of each row, on the second,
 *          and so on, or undefined if the rows differ in length.
 */
function callsOnEach(f: L.Value, rows: L.Value[][]): A.Exp[] | undefined {
  const length = rows.length === 0 ? 0 : rows[0].length
  return rows.every((row) => row.length === length)
    ? Array.from({ length }, (_, i) => call(f, ...rows.map((row) => row[i])))
    : undefined
}

///// The rules ////////////////////////////////////////////////////////////////

// (reduce f (list x y z ...)) ~> (reduce f (list (f x y) z ...))
const reduce: Rule = ({ again, lib }, f: L.Value, l: L.List) => {
  if (l === null) return undefined
  if (l.tail === null) return lit(l.head)
  const first = call(f, l.head, l.tail.head)
  const rest = l.tail.tail
  return rest === null
    ? first
    : again(lit(f), lib('list', first, ...L.listToVector(rest).map(lit)))
}

/** The functions that walk a list or vector, which is their last argument. */
const walks = new Map<string, Rule>(Object.entries<Rule>({
  // (map f (list x ...)) ~> (list (f x) ...)
  map: ({ lib }, f: L.Value, ...ls: L.List[]) => {
    const calls = callsOnEach(f, ls.map(L.listToVector))
    return calls?.length === 0 ? lit(null) : calls && lib('list', ...calls)
  },

  // (vector-map f (vector x ...)) ~> (vector (f x) ...)
  'vector-map': ({ lib }, f: L.Value, ...vs: L.Vector[]) => {
    const calls = callsOnEach(f, vs)
    return calls && lib('vector', ...calls)
  },

  // (andmap f (list x ...)) ~> (and (f x) ...)
  andmap: (_, f: L.Value, ...ls: L.List[]) => {
    const calls = callsOnEach(f, ls.map(L.listToVector))
    return calls && A.mkAnd(calls)
  },

  // (ormap f (list x ...)) ~> (or (f x) ...)
  ormap: (_, f: L.Value, ...ls: L.List[]) => {
    const calls = callsOnEach(f, ls.map(L.listToVector))
    return calls && A.mkOr(calls)
  },

  // (filter f (list x xs ...)) ~>
  //   (if (f x) (cons x (filter f (list xs ...))) (filter f (list xs ...)))
  filter: ({ again, lib }, f: L.Value, l: L.List) => {
    if (l === null) return lit(null)
    const rest = again(lit(f), lit(l.tail))
    return A.mkIf(call(f, l.head), lib('cons', lit(l.head), rest), rest)
  },

  // (vector-filter f (vector x ...)) ~> (list->vector (filter f (list x ...)))
  'vector-filter': ({ lib }, f: L.Value, v: L.Vector) =>
    lib('list->vector', lib('filter', lit(f), lit(L.vectorToList(v)))),

  // (fold f v (list x xs ...)) ~> (fold f (f v x) (list xs ...))
  fold: ({ again }, f: L.Value, v: L.Value, l: L.List) =>
    l === null ? lit(v) : again(lit(f), call(f, v, l.head), lit(l.tail)),

  // (fold-left f v (list x xs ...)) ~> (fold-left f (f x v) (list xs ...))
  'fold-left': ({ again }, f: L.Value, v: L.Value, l: L.List) =>
    l === null ? lit(v) : again(lit(f), call(f, l.head, v), lit(l.tail)),

  // (fold-right f v (list x xs ...)) ~> (f x (fold-right f v (list xs ...)))
  'fold-right': ({ again }, f: L.Value, v: L.Value, l: L.List) =>
    l === null
      ? lit(v)
      : A.mkApp(lit(f), [lit(l.head), again(lit(f), lit(v), lit(l.tail))]),

  reduce,
  'reduce-left': reduce,

  // (reduce-right f (list x xs ...)) ~> (f x (reduce-right f (list xs ...)))
  'reduce-right': ({ again }, f: L.Value, l: L.List) => {
    if (l === null) return undefined
    return l.tail === null
      ? lit(l.head)
      : A.mkApp(lit(f), [lit(l.head), again(lit(f), lit(l.tail))])
  },
}))

// (|> v f g ...) ~> (|> v' g ...), where v' is the value of (f v)
const pipe: Rule = ({ again }, v: L.Value, ...fs: L.Value[]) => {
  if (fs.length === 0) return lit(v)
  const [f, ...rest] = fs
  const next = quietly(call(f, v))
  return rest.length === 0 ? next : again(next, ...rest.map(lit))
}

// ((compose f g ...) x) ~> (f (g (... x)))
const applyComposed =
  (fs: L.Value[]): Rule =>
  (_, x: L.Value) =>
    fs.reduceRight<A.Exp>((arg, f) => A.mkApp(lit(f), [arg]), lit(x))

///// Unfolding a call /////////////////////////////////////////////////////////

/** @returns true iff `v`, a list or vector, is short enough to unfold. */
function isShort(v: L.Value): boolean {
  if (L.isArray(v)) return v.length <= MAX_UNFOLDED_LENGTH
  let rest = v as L.List
  for (let i = 0; i < MAX_UNFOLDED_LENGTH && rest !== null; i++) {
    rest = rest.tail
  }
  return rest === null
}

/** @returns the rule for the call `(fn ...args)`, if it has one. */
function ruleFor(fn: L.Closure, args: L.Value[]): Rule | undefined {
  const composed = composedFns(fn)
  if (composed !== undefined) {
    return args.length === 1 ? applyComposed(composed) : undefined
  }
  // A name alone does not make this the library's function. The student may
  // have defined it, even as one that library code made: `(define map (l-s ...))`
  // is `builtin` too, but only a function the library documents has a contract.
  if (fn.origin !== 'builtin' || fn.contract === undefined) return undefined
  if (fn.name === '|>') return pipe
  const walk = walks.get(fn.name ?? '')
  // With no list at all, as in `(map f)`, the last argument is the function.
  if (walk === undefined || args.length < 2) return undefined
  return isShort(args[args.length - 1]) ? walk : undefined
}

/** @returns the library function `name`, as the library itself sees it. */
function libraryFn(home: L.Env, name: string): L.Value {
  const v = home.lookupFree(name)
  if (v === L.UNBOUND) {
    throw new L.ICE('unfold', `No such library function: ${name}`)
  }
  return v
}

/**
 * @returns `blk` with every op at `range`. The student wrote none of it, so an
 *          error in it belongs to the call that it came from.
 */
const at = (blk: L.Blk, range: L.Range): L.Blk =>
  blk.map((op) =>
    op.tag === 'if'
      ? { ...op, range, thenB: at(op.thenB, range), elseB: at(op.elseB, range) }
      : { ...op, range },
  )

/**
 * @param range where the call was written
 * @returns what to run in place of the call `(fn ...args)` in a traced run, or
 *          undefined if the call is one step.
 */
export function unfold(
  fn: L.Closure,
  args: L.Value[],
  range: L.Range,
): Unfolding | undefined {
  const rule = ruleFor(fn, args)
  const home = fn.home
  if (rule === undefined || home === undefined) return undefined
  const exp = rule(
    {
      again: (...es) => A.mkApp(lit(fn), es),
      lib: (name, ...es) => A.mkApp(lit(libraryFn(home.topLevelEnv, name)), es),
    },
    ...(args as never[]),
  )
  if (exp === undefined) return undefined
  const blk = at(lowerExpr(expandExpr(exp)), range)
  // If what runs first is quiet, the step before it says nothing new.
  const first = blk.find((op) => op.tag !== 'lit')
  return { blk, shown: !(first?.tag === 'probe' && first.fn === hide) }
}
