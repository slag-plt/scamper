import { Range, rangeContainsRange } from '../lpm'
import { ScamperDiagnostic, mkDiagnostic } from './diagnostic.js'
import * as A from './ast.js'
import { parseFunctionDocFromComments } from './docstring/docstring.js'
import { isExampleTag } from './docstring/tags/example-tag.js'
import { expandExpr } from './expansion.js'
import { ValueRecorder } from './recorder.js'

/**
 * The ordered list of an expression's immediate sub-expression "slots" --
 * each one pairs the child expression with a function that rebuilds the
 * parent with that one child replaced. Used by recordExp to find the smallest
 * sub-expression covering a range.
 */
interface Slot {
  exp: A.Exp
  rebuild: (replacement: A.Exp) => A.Exp
}

function slotsOf(exp: A.Exp): Slot[] {
  switch (exp.tag) {
    // Atomic: a hole, like a literal or a name, has no sub-expression to query,
    // and nothing with an unknown in it gets this far.
    case 'lit':
    case 'id':
    case 'hole':
    case 'unknown':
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

/** Has each evaluation of `body` noted as a call of the function it is in. */
const recordCalls = (body: A.Exp, rec: ValueRecorder): A.Exp =>
  A.withProbes(body, { before: [rec.enter], after: [] })

/** An expression marked to record part of itself. */
interface Recorded {
  exp: A.Exp
  /** Where the part being recorded is. */
  range: Range
  /** The parameters of the innermost function around it, if there is one. */
  params?: A.Identifier[]
}

/**
 * Marks the smallest expression in `exp` that covers `range` to be recorded.
 * A function's name in call position stands for the whole call, since the
 * function itself is rarely what is being asked about.
 */
function recordExp(exp: A.Exp, range: Range, rec: ValueRecorder): Recorded {
  const slot = slotsOf(exp).find((s) => rangeContainsRange(s.exp.range, range))
  const isCallee = exp.tag === 'app' && slot?.exp === exp.head && A.isVar(exp.head)
  if (slot === undefined || isCallee) {
    return {
      exp: A.withProbes(exp, { before: [rec.reach], after: [rec.record] }),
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
  const body = recordCalls(fn.body, rec)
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
    return queryError('Highlight one expression to see its values.')
  }
  if (stmt.tag === 'import' || stmt.tag === 'struct' || stmt.tag === 'export') {
    return queryError(`This ${stmt.tag} has no value to show.`)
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
      ? recordCalls(recorded.exp, recorder)
      : recorded.exp
  const params = (recorded.params ?? []).map((p) => p.name)
  const start = A.mkStmtExp(
    A.withProbes(A.mkLit(undefined), { before: [recorder.start], after: [] }),
  )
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
        `${stmt.name.name} needs an @example in its comment, so that there is a call to show values from.`,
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
