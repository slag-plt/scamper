import * as A from './ast.js'
import { pairs } from './util.js'

// Sugaring is the dual of expansion (expansion.ts): a recursive AST -> AST walk
// (sugarExpr / sugarStmt / sugarProgram) that recovers the derived forms `and`,
// `or`, `begin`, `cond`, and `#(...)` from the core `if`/`let`/`lambda` shapes
// they expand to.
//
// Recovery is *exact*, not heuristic. Expansion tags every node it inserts with
// a `provenance` (see L.Provenance), and that tag is threaded through the LPM op
// and restored on raise, so a node is recovered only when it genuinely came from
// expanding that derived form. A hand-written `(if e #t #f)`, or a
// `(let ([_ e]) body)`, or an `(error "...")` -- none of which carry a
// provenance -- is left untouched, so there is no over-sugaring.
//
// Each form's operands are collected from the tagged chain and then sugared
// *recursively*, so a derived form nested inside a recovered one -- in an
// operand, a branch, or the body -- is itself recovered rather than lost.
//
// N.B., `sugarExpr` is what the reduction tracer uses (trace.ts). The
// statement-level entry points `sugarStmt` / `sugarProgram` -- including
// `define-export` recovery, which spans two statements -- have no production
// caller yet; they provide the exact program-level round trip
// (`sugarProgram(expandProgram(p))`) the derived statement forms are specified
// against, and are exercised by the sugar / exports test suites.

/**
 * @return the operands of an `and` if `e` is (the head of) its expansion, else
 * null. `(and e1 ... ek)` expands to a `provenance:'and'`-tagged right-nested
 * `(if ei <rest> #f)` chain whose base is a tagged `#t`.
 */
function collectAnd(e: A.Exp): A.Exp[] | null {
  if (e.provenance !== 'and') return null
  if (e.tag === 'lit' && e.value === true) return [] // base of the chain
  if (e.tag === 'if') {
    const rest = collectAnd(e.ifB)
    if (rest !== null) return [e.guard, ...rest]
  }
  return null
}

/**
 * @return the operands of an `or` if `e` is (the head of) its expansion, else
 * null. `(or e1 ... ek)` expands to a `provenance:'or'`-tagged right-nested
 * `(if ei #t <rest>)` chain whose base is a tagged `#f`.
 */
function collectOr(e: A.Exp): A.Exp[] | null {
  if (e.provenance !== 'or') return null
  if (e.tag === 'lit' && e.value === false) return [] // base of the chain
  if (e.tag === 'if') {
    const rest = collectOr(e.elseB)
    if (rest !== null) return [e.guard, ...rest]
  }
  return null
}

/** A `cond`'s recovered clauses, plus its `[else ...]` body if it had one. */
interface CondClauses {
  branches: { test: A.Exp; body: A.Exp }[]
  elseBody?: A.Exp
}

/**
 * @return the clauses of a `cond` if `e` is (the head of) its expansion, else
 * null. `(cond [t1 b1] ... [tk bk])` expands to a `provenance:'cond'`-tagged
 * right-nested `(if ti bi <rest>)` chain whose base is the tagged fall-through
 * error sentinel (the only app expansion inserts). A final `[else eb]` clause
 * replaces that base with `eb`, and its `if` is tagged `'cond-else'` -- which is
 * what tells the base apart from a nested `cond` sitting in the else body.
 */
function collectCond(e: A.Exp): CondClauses | null {
  if (e.tag === 'if' && e.provenance === 'cond-else') {
    return { branches: [{ test: e.guard, body: e.ifB }], elseBody: e.elseB }
  }
  if (e.provenance !== 'cond') return null
  if (e.tag === 'app') return { branches: [] } // the fall-through error sentinel
  if (e.tag === 'if') {
    const rest = collectCond(e.elseB)
    if (rest !== null) {
      return {
        branches: [{ test: e.guard, body: e.ifB }, ...rest.branches],
        elseBody: rest.elseBody,
      }
    }
  }
  return null
}

/**
 * @return the sequenced expressions of a `begin` if `e` is its expansion -- a
 * `provenance:'begin'`-tagged single wildcard-binding let chain -- else null.
 */
function flattenBegin(e: A.Exp): A.Exp[] | null {
  if (
    e.provenance === 'begin' &&
    e.tag === 'let' &&
    e.bindings.length === 1 &&
    e.bindings[0].pat.tag === 'pwild'
  ) {
    return [e.bindings[0].value, ...(flattenBegin(e.body) ?? [e.body])]
  }
  return null
}

export function sugarExpr(e: A.Exp): A.Exp {
  switch (e.tag) {
    // Core and atomic: each is already its own surface spelling.
    case 'lit':
    case 'id':
    case 'hole':
    case 'unknown':
      return e

    case 'app': {
      // A tagged application is the expansion of a vector or map literal; the
      // operands are sugared recursively, as everywhere else here.
      if (e.provenance === 'vector-lit') {
        return A.mkVec(e.args.map(sugarExpr), e.range)
      }
      if (e.provenance === 'obj-lit') {
        return A.mkObj(
          pairs(e.args.map(sugarExpr)).map(([key, value]) => ({ key, value })),
          e.range,
        )
      }
      return A.mkApp(sugarExpr(e.head), e.args.map(sugarExpr), e.range)
    }

    case 'lam': {
      if (e.provenance === 'anon-fn') {
        // The lambda an `#(...)` expanded to: recover `#(body)` directly. The
        // synthesized `%` parameters are dropped, as they are re-derived from
        // the `%` references the body still carries.
        return A.mkAnonFn(sugarExpr(e.body), e.range)
      }
      return A.mkLam(e.params, sugarExpr(e.body), e.range, e.restParam)
    }

    case 'if': {
      // A tagged `if` is the head of exactly one of and/or/cond; recover it and
      // sugar the collected operands so nested derived forms are recovered too.
      const and = collectAnd(e)
      if (and !== null) return A.mkAnd(and.map(sugarExpr), e.range)
      const or = collectOr(e)
      if (or !== null) return A.mkOr(or.map(sugarExpr), e.range)
      const cond = collectCond(e)
      if (cond !== null) {
        return A.mkCond(
          cond.branches.map((b) => ({
            test: sugarExpr(b.test),
            body: sugarExpr(b.body),
          })),
          e.range,
          cond.elseBody === undefined ? undefined : sugarExpr(cond.elseBody),
        )
      }
      // An untagged `if`: still sugar its parts so nested derived forms survive.
      return A.mkIf(
        sugarExpr(e.guard),
        sugarExpr(e.ifB),
        sugarExpr(e.elseB),
        e.range,
      )
    }

    case 'let': {
      // A tagged single wildcard-binding let is a `begin`.
      const begin = flattenBegin(e)
      if (begin !== null) {
        return A.mkBegin(begin.map(sugarExpr), e.range)
      }
      return A.mkLet(
        e.bindings.map((b) => ({ pat: b.pat, value: sugarExpr(b.value) })),
        sugarExpr(e.body),
        e.range,
      )
    }

    case 'match':
      return A.mkMatch(
        sugarExpr(e.scrutinee),
        e.branches.map((b) => ({ pat: b.pat, body: sugarExpr(b.body) })),
        e.range,
      )

    // Derived forms are not produced by expansion, but a caller may sugar a
    // non-core AST; recurse so their sub-expressions are still handled.
    case 'begin':
      return A.mkBegin(e.exps.map(sugarExpr), e.range)
    case 'and':
      return A.mkAnd(e.exps.map(sugarExpr), e.range)
    case 'or':
      return A.mkOr(e.exps.map(sugarExpr), e.range)
    case 'cond':
      return A.mkCond(
        e.branches.map((b) => ({
          test: sugarExpr(b.test),
          body: sugarExpr(b.body),
        })),
        e.range,
        e.elseBody === undefined ? undefined : sugarExpr(e.elseBody),
      )
    case 'anonfn':
      return A.mkAnonFn(sugarExpr(e.body), e.range)
    case 'vec':
      return A.mkVec(e.exps.map(sugarExpr), e.range)
    case 'obj':
      return A.mkObj(
        e.pairs.map(({ key, value }) => ({
          key: sugarExpr(key),
          value: sugarExpr(value),
        })),
        e.range,
      )
  }
}

export function sugarStmt(s: A.Stmt): A.Stmt {
  switch (s.tag) {
    case 'import':
    case 'struct':
    case 'export':
      return s
    case 'define':
      return A.mkDefine(s.name, sugarExpr(s.value), s.range, s.docComments)
    case 'defexport':
      return A.mkDefineExport(s.name, sugarExpr(s.value), s.range, s.docComments)
    case 'display':
      return A.mkDisp(sugarExpr(s.value), s.range)
    case 'stmtexp':
      return A.mkStmtExp(sugarExpr(s.expr), s.range)
  }
}

/**
 * @return the define-export a `(define x e)` immediately followed by `(export x)`
 * came from, if both carry the `define-export` provenance expansion tagged them
 * with (see expandStmt), else null. A hand-written define + export pair is not
 * tagged, so it is left as two statements -- recovery is exact, not heuristic.
 */
function collectDefineExport(
  s: A.Stmt,
  next: A.Stmt | undefined,
): A.DefineExport | null {
  if (
    s.tag === 'define' &&
    s.provenance === 'define-export' &&
    next?.tag === 'export' &&
    next.provenance === 'define-export' &&
    next.names.length === 1 &&
    next.names[0].name === s.name.name
  ) {
    return A.mkDefineExport(s.name, sugarExpr(s.value), s.range, s.docComments)
  }
  return null
}

export function sugarProgram(prog: A.Prog): A.Prog {
  // A left-to-right fold rather than a map: a define-export expands to *two*
  // statements, so recovering it collapses an adjacent (tagged) define + export
  // pair back into one.
  const out: A.Prog = []
  for (let i = 0; i < prog.length; i++) {
    const defexport = collectDefineExport(prog[i], prog[i + 1])
    if (defexport !== null) {
      out.push(defexport)
      i++ // consume the paired export
    } else {
      out.push(sugarStmt(prog[i]))
    }
  }
  return out
}
