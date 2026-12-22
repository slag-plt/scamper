import {
  Loc,
  Range,
  Value,
  locToString,
  rangeContains,
  rangeContainsRange,
} from '../lpm'
import { ScamperDiagnostic, mkDiagnostic } from './diagnostic.js'
import * as A from './ast.js'
import { parseFunctionDocFromComments } from './docstring/docstring.js'
import { isExampleTag } from './docstring/tags/example-tag.js'
import { expandExpr } from './expansion.js'
import { ValueRecorder } from './recorder.js'

/**
 * The result of locating a queried statement: either the rewritten program
 * and reported range, or a diagnostic explaining why the location is invalid.
 */
export type QueryResult =
  | { ok: true; prog: A.Prog; range: Range }
  | { ok: false; diagnostic: ScamperDiagnostic }

/**
 * @returns on success, prog with the statement at [queryLoc] having its
 *          deepest queried sub-expression wrapped in an `(##report## ...)`
 *          application, plus the range of that inner reported expression;
 *          otherwise a diagnostic
 */
export function getQueriedProgram(prog: A.Prog, queryLoc: Loc): QueryResult {
  const queriedI = prog.findIndex((stmt) => rangeContains(stmt.range, queryLoc))
  if (queriedI < 0) {
    return {
      ok: false,
      diagnostic: mkDiagnostic(
        'Query',
        'error',
        `Received invalid query location: ${locToString(queryLoc)}`,
      ),
    }
  }
  const { stmt, range } = getReportedStmt(prog[queriedI], queryLoc)
  return {
    ok: true,
    prog: prog.map((s, i) => (i === queriedI ? stmt : s)),
    range,
  }
}

/**
 * Precondition: stmt.range contains queryLoc
 */
export function getReportedStmt(
  stmt: A.Stmt,
  queryLoc: Loc,
): { stmt: A.Stmt; range: Range } {
  switch (stmt.tag) {
    case 'define': {
      const inner = getReportedExp(stmt.value, queryLoc)
      return {
        stmt: A.mkDefine(stmt.name, inner.exp, stmt.range, stmt.docComments),
        range: inner.range,
      }
    }
    case 'defexport': {
      const inner = getReportedExp(stmt.value, queryLoc)
      return {
        stmt: A.mkDefineExport(stmt.name, inner.exp, stmt.range, stmt.docComments),
        range: inner.range,
      }
    }
    case 'display': {
      const inner = getReportedExp(stmt.value, queryLoc)
      return { stmt: A.mkDisp(inner.exp, stmt.range), range: inner.range }
    }
    case 'stmtexp': {
      const inner = getReportedExp(stmt.expr, queryLoc)
      return { stmt: A.mkStmtExp(inner.exp, stmt.range), range: inner.range }
    }
    case 'import':
    case 'struct':
    case 'export':
      // N.B., these have no expression content to report on. In practice
      // this is unreachable from the UI: the caller (tokenizeAndParse) only
      // ever acts on the result when the queried statement is a `define`/
      // `define-export` with a docstring, so querying one of these is always
      // rejected downstream regardless of what's returned here.
      return { stmt, range: stmt.range }
  }
}

/**
 * The ordered list of an expression's immediate sub-expression "slots" --
 * each one pairs the child expression with a function that rebuilds the
 * parent with that one child replaced. Used by getReportedExp to find the
 * most specific sub-expression containing the query location.
 */
interface Slot {
  exp: A.Exp
  rebuild: (replacement: A.Exp) => A.Exp
}

function slotsOf(exp: A.Exp): Slot[] {
  switch (exp.tag) {
    // Atomic: a hole, like a literal or a name, has no sub-expression to query.
    case 'lit':
    case 'id':
    case 'hole':
      return []

    case 'app':
      return [
        { exp: exp.head, rebuild: (r) => A.mkApp(r, exp.args, exp.range) },
        ...exp.args.map((a, i) => ({
          exp: a,
          rebuild: (r: A.Exp) =>
            A.mkApp(
              exp.head,
              exp.args.map((x, j) => (j === i ? r : x)),
              exp.range,
            ),
        })),
      ]

    case 'lam':
      return [
        {
          exp: exp.body,
          rebuild: (r) => A.mkLam(exp.params, r, exp.range, exp.restParam),
        },
      ]

    case 'if':
      return [
        {
          exp: exp.guard,
          rebuild: (r) => A.mkIf(r, exp.ifB, exp.elseB, exp.range),
        },
        {
          exp: exp.ifB,
          rebuild: (r) => A.mkIf(exp.guard, r, exp.elseB, exp.range),
        },
        {
          exp: exp.elseB,
          rebuild: (r) => A.mkIf(exp.guard, exp.ifB, r, exp.range),
        },
      ]

    // "and"/"or"/"begin" all share the same shape (a flat list of
    // sub-expressions), differing only in which constructor rebuilds them.
    case 'and':
    case 'or':
    case 'begin': {
      const mk = {
        and: A.mkAnd,
        or: A.mkOr,
        begin: A.mkBegin,
      }[exp.tag]
      return exp.exps.map((e, i) => ({
        exp: e,
        rebuild: (r: A.Exp) =>
          mk(
            exp.exps.map((x, j) => (j === i ? r : x)),
            exp.range,
          ),
      }))
    }

    case 'anonfn':
      return [
        { exp: exp.body, rebuild: (r) => A.mkAnonFn(r, exp.range) },
      ]

    case 'let': {
      return [
        ...exp.bindings.map((b, i) => ({
          exp: b.value,
          rebuild: (r: A.Exp) =>
            A.mkLet(
              exp.bindings.map((x, j) =>
                j === i ? { pat: x.pat, value: r } : x,
              ),
              exp.body,
              exp.range,
            ),
        })),
        {
          exp: exp.body,
          rebuild: (r: A.Exp) => A.mkLet(exp.bindings, r, exp.range),
        },
      ]
    }

    case 'cond': {
      const elseBody = exp.elseBody
      return [
        ...exp.branches.flatMap((b, i) => [
          {
            exp: b.test,
            rebuild: (r: A.Exp) =>
              A.mkCond(
                exp.branches.map((x, j) =>
                  j === i ? { test: r, body: x.body } : x,
                ),
                exp.range,
                elseBody,
              ),
          },
          {
            exp: b.body,
            rebuild: (r: A.Exp) =>
              A.mkCond(
                exp.branches.map((x, j) =>
                  j === i ? { test: x.test, body: r } : x,
                ),
                exp.range,
                elseBody,
              ),
          },
        ]),
        ...(elseBody === undefined
          ? []
          : [
              {
                exp: elseBody,
                rebuild: (r: A.Exp) =>
                  A.mkCond(exp.branches, exp.range, r),
              },
            ]),
      ]
    }

    case 'match':
      return [
        {
          exp: exp.scrutinee,
          rebuild: (r) => A.mkMatch(r, exp.branches, exp.range),
        },
        // N.B., patterns aren't reportable expressions -- only branch bodies
        // are considered here, matching the fact that a match branch's
        // pattern is never itself evaluated at runtime.
        ...exp.branches.map((b, i) => ({
          exp: b.body,
          rebuild: (r: A.Exp) =>
            A.mkMatch(
              exp.scrutinee,
              exp.branches.map((x, j) =>
                j === i ? { pat: x.pat, body: r } : x,
              ),
              exp.range,
            ),
        })),
      ]

    case 'vec':
      return exp.exps.map((e, i) => ({
        exp: e,
        rebuild: (r: A.Exp) =>
          A.mkVec(
            exp.exps.map((x, j) => (j === i ? r : x)),
            exp.range,
          ),
      }))

    case 'obj':
      return exp.pairs.flatMap((p, i) => [
        {
          exp: p.key,
          rebuild: (r: A.Exp) =>
            A.mkObj(
              exp.pairs.map((x, j) =>
                j === i ? { key: r, value: x.value } : x,
              ),
              exp.range,
            ),
        },
        {
          exp: p.value,
          rebuild: (r: A.Exp) =>
            A.mkObj(
              exp.pairs.map((x, j) => (j === i ? { key: x.key, value: r } : x)),
              exp.range,
            ),
        },
      ])
  }
}

/**
 * Precondition: exp.range contains queryLoc
 */
export function getReportedExp(
  exp: A.Exp,
  queryLoc: Loc,
): { exp: A.Exp; range: Range } {
  for (const slot of slotsOf(exp)) {
    if (rangeContains(slot.exp.range, queryLoc)) {
      const inner = getReportedExp(slot.exp, queryLoc)
      return { exp: slot.rebuild(inner.exp), range: inner.range }
    }
  }
  // N.B., none of this expression's sub-expression slots contain the query
  // location, but the expression itself does (by precondition) -- so the
  // query must have landed on syntax that belongs to this node itself (a
  // keyword, a bracket, or a leaf with no children at all). Wrap the whole
  // thing.
  return {
    exp: A.mkApp(A.mkId('##report##', exp.range), [exp], exp.range),
    range: exp.range,
  }
}

///// Recording every value /////

/** A program that records every value an expression takes. */
export interface Recording {
  prog: A.Prog
  recorder: ValueRecorder
  /** Where the recorded expression is. */
  range: Range
  /** The parameters of the function around it: what each row's `args` are. */
  params: string[]
  /** The calls it can be recorded in, or none if it runs with the file. */
  examples: string[]
}

export type RecordingResult =
  | { ok: true; recording: Recording }
  | { ok: false; diagnostics: ScamperDiagnostic[] }

const callName = '##call##'

/** Builds a call to one of a recorder's methods, embedded as a literal. */
function mkRecorderCall(method: Value, args: A.Exp[], range: Range): A.Exp {
  return A.mkApp(A.mkLit(method, range), args, range)
}

/** Wraps the body of a function so that each call of it is noted. */
function recordCalls(body: A.Exp, params: A.Identifier[], rec: ValueRecorder): A.Exp {
  const range = body.range
  const call = A.mkId(callName, range)
  return A.mkLet(
    [{ pat: call, value: mkRecorderCall(rec.enter, params, range) }],
    mkRecorderCall(rec.leave, [call, body], range),
    range,
  )
}

/** An expression rewritten to record part of itself. */
interface Recorded {
  exp: A.Exp
  /** Where the part being recorded is. */
  range: Range
  /** The parameters of the innermost function around it, if there is one. */
  params?: A.Identifier[]
}

/**
 * Rewrites `exp` to record the smallest expression in it that covers `range`.
 * A function's name in call position stands for the whole call, since the
 * function itself is rarely what is being asked about.
 */
function recordExp(exp: A.Exp, range: Range, rec: ValueRecorder): Recorded {
  const slot = slotsOf(exp).find((s) => rangeContainsRange(s.exp.range, range))
  const isCallee = exp.tag === 'app' && slot?.exp === exp.head && A.isVar(exp.head)
  if (slot === undefined || isCallee) {
    const call = A.mkId(callName, exp.range)
    const reached = mkRecorderCall(rec.reach, [call], exp.range)
    return {
      exp: mkRecorderCall(rec.record, [reached, exp], exp.range),
      range: exp.range,
    }
  }

  const inner = recordExp(slot.exp, range, rec)
  const rebuilt = slot.rebuild(inner.exp)
  if (inner.params !== undefined) return { ...inner, exp: rebuilt }
  // Expanded early, since only then does a `#(...)` have parameters to record.
  const fn = rebuilt.tag === 'anonfn' ? expandExpr(rebuilt) : rebuilt
  if (fn.tag !== 'lam') return { ...inner, exp: rebuilt }
  const params = fn.restParam ? [...fn.params, fn.restParam] : fn.params
  const body = recordCalls(fn.body, params, rec)
  return {
    exp: A.mkLam(fn.params, body, fn.range, fn.restParam, fn.provenance),
    range: inner.range,
    params,
  }
}

function queryError(message: string): RecordingResult {
  return { ok: false, diagnostics: [mkDiagnostic('Query', 'error', message)] }
}

/**
 * Builds the program that records the smallest expression covering `range`.
 *
 * An expression inside a documented function is recorded while one of the
 * function's `@example`s runs, after the whole file has. Any other is recorded
 * as the statement it is in runs, and the file goes no further.
 *
 * @param range the highlighted source, or an empty range at the cursor
 * @param example which of the function's examples to run
 */
export function recordingProgram(
  prog: A.Prog,
  range: Range,
  example = 0,
  recorder: ValueRecorder = new ValueRecorder(),
): RecordingResult {
  const index = prog.findIndex((s) => rangeContainsRange(s.range, range))
  const stmt = prog.at(index)
  if (index < 0 || stmt === undefined) {
    return queryError('Highlight one expression to see its values')
  }
  if (stmt.tag === 'import' || stmt.tag === 'struct' || stmt.tag === 'export') {
    return queryError(`This ${stmt.tag} has no value to show`)
  }

  const isDefine = stmt.tag === 'define' || stmt.tag === 'defexport'
  const value = stmt.tag === 'stmtexp' ? stmt.expr : stmt.value
  // Anywhere in a function's definition outside its body -- its name, its
  // parameters -- asks about what the function returns.
  const isFunction = value.tag === 'lam' || value.tag === 'anonfn'
  const target =
    isDefine && isFunction && !rangeContainsRange(value.body.range, range)
      ? value.body.range
      : range
  const recorded = recordExp(value, target, recorder)
  const exp =
    recorded.params === undefined
      ? recordCalls(recorded.exp, [], recorder)
      : recorded.exp
  const params = (recorded.params ?? []).map((p) => p.name)
  const start = A.mkStmtExp(mkRecorderCall(recorder.start, [], stmt.range))
  const rewritten = replaceValue(stmt, exp)

  if (isDefine && recorded.params !== undefined) {
    const { doc, diagnostics } = parseFunctionDocFromComments(stmt.docComments ?? [])
    if (diagnostics.length > 0) return { ok: false, diagnostics }
    const calls = (doc?.tags ?? [])
      .filter((t) => isExampleTag(t))
      .map((t) => t.contents.functionCall)
    const call = calls.at(example)
    if (call !== undefined) {
      const file = prog.map((s, i) => (i === index ? rewritten : s))
      return {
        ok: true,
        recording: {
          prog: [...file, start, A.mkStmtExp(call, call.range)],
          recorder,
          range: recorded.range,
          params,
          examples: calls.map(A.expToString),
        },
      }
    }
    if (isFunction) {
      return queryError(
        `${stmt.name.name} needs an @example, so there is a call to show values from`,
      )
    }
  }

  return {
    ok: true,
    recording: {
      prog: [...prog.slice(0, index), start, rewritten],
      recorder,
      range: recorded.range,
      params,
      examples: [],
    },
  }
}

/** @returns `stmt` with the expression it evaluates replaced. */
function replaceValue(
  stmt: A.Define | A.DefineExport | A.Disp | A.StmtExp,
  exp: A.Exp,
): A.Stmt {
  switch (stmt.tag) {
    case 'define':
      return A.mkDefine(stmt.name, exp, stmt.range, stmt.docComments)
    case 'defexport':
      return A.mkDefineExport(stmt.name, exp, stmt.range, stmt.docComments)
    case 'display':
      return A.mkDisp(exp, stmt.range)
    case 'stmtexp':
      return A.mkStmtExp(exp, stmt.range)
  }
}
