import * as S from '../lpm'
import { Loc, Range, firstLineSpan, rangeContains } from '../lpm'
import { lowerProgram } from './codegen.js'
import { expandProgram } from './expansion.js'
import { ScamperDiagnostic, mkDiagnostic } from './diagnostic.js'
import { scopeCheckProgram } from './scope.js'
import { FiberRaiser } from '../lpm/raiser.js'
import { raiseFiber } from './raise.js'
import { ParseOptions, parseProgramFromSource } from './lezer-bridge.js'
import { Exp, mkDisp, Prog } from './ast.js'
import { getQueriedProgram, Recording, recordingProgram } from './query'
import { isExampleTag } from './docstring/tags/example-tag'
import { parseFunctionDocFromComments } from './docstring/docstring.js'
import { collectExamples, mkCheckProgram } from './examples.js'
import { contractProgram } from './contract.js'
// N.B., src/lib/index.ts compiles and runs its own Scamper source (the
// builtin libraries) through this module's `compile()` at load time, which
// makes this a circular import. Keeping it as the *last* import here matters:
// by the time this module re-enters (via that circular reference back into
// `compile()`), every other export `compile()` depends on must already be
// bound, or the reentrant call sees them mid-TDZ.
import { builtinLibs } from '../lib'

export const fiberRaiser: FiberRaiser<Exp> = {
  // Each core surface form has a 1:1 IR op, so raising is a direct inverse --
  // no un-sugaring pass is needed.
  raise: (fiber) => raiseFiber(fiber),
  equals: S.equals,
}

/** The result of parsing: the program (absent on a fatal parse error) and any diagnostics. */
export interface ParseResult {
  program?: Prog
  diagnostics: ScamperDiagnostic[]
}

/** A ParseResult from a query parse, additionally carrying the reported range. */
export interface QueryParseResult extends ParseResult {
  queriedRange?: Range
}

/**
 * Parses source to a raw AST. With a `queryLoc`, instead rewrites the queried
 * definition's example for on-demand evaluation (see the query/example-tag
 * feature) and reports the queried range.
 * @param queryLoc a cursor position to build a query program around, if any
 * @param opts parse-level knobs; see ParseOptions
 * @returns the program (absent on a fatal parse or query error) and any diagnostics
 */
export function tokenizeAndParse(
  src: string,
  queryLoc?: undefined,
  opts?: ParseOptions,
): ParseResult
export function tokenizeAndParse(
  src: string,
  queryLoc: Loc,
  opts?: ParseOptions,
): QueryParseResult
export function tokenizeAndParse(
  src: string,
  queryLoc?: Loc,
  opts: ParseOptions = {},
): ParseResult | QueryParseResult {
  const diagnostics: ScamperDiagnostic[] = []
  const program = parseProgramFromSource(diagnostics, src, opts)
  if (diagnostics.length > 0) {
    // A parse error leaves no usable program.
    return { diagnostics }
  }

  if (!queryLoc) {
    return { program, diagnostics }
  }

  // given cursor position, find the deepest queried sub-expression and wrap
  // it in a report expression
  const queried = getQueriedProgram(program, queryLoc)
  if (!queried.ok) {
    return { diagnostics: [queried.diagnostic] }
  }
  const queriedProgram = queried.prog
  const queriedRange = firstLineSpan(queried.range, src)

  // determine if query loc inside define statement
  const queriedStmt = queriedProgram.find((s) => rangeContains(s.range, queryLoc))
  if (
    (queriedStmt?.tag !== 'define' && queriedStmt?.tag !== 'defexport') ||
    queriedStmt.docComments === undefined
  ) {
    return {
      diagnostics: [
        mkDiagnostic(
          'Query',
          'error',
          'Querying is only allowed within function definitions with docstrings',
        ),
      ],
    }
  }
  // docstring parsing is deferred until here, since it's only ever needed
  // for this on-demand query/example-tag feature -- a malformed docstring
  // fails the query itself rather than blocking compilation altogether.
  const { doc, diagnostics: docDiagnostics } = parseFunctionDocFromComments(
    queriedStmt.docComments,
  )
  if (docDiagnostics.length > 0) {
    return { diagnostics: docDiagnostics }
  }
  if (doc === undefined) {
    return {
      diagnostics: [
        mkDiagnostic(
          'Query',
          'error',
          'Querying is only allowed within function definitions with docstrings',
        ),
      ],
    }
  }
  // find example tag if exists
  const exampleTags = doc.tags.filter((t) => isExampleTag(t))
  // TODO: only choosing first example tag for input prototype
  const firstExample = exampleTags.at(0)
  if (!firstExample) {
    return {
      diagnostics: [
        mkDiagnostic('Query', 'error', 'Querying requires an example tag'),
      ],
    }
  }
  queriedProgram.push(mkDisp(firstExample.contents.functionCall))
  return { program: queriedProgram, queriedRange, diagnostics: [] }
}

/** Knobs for {@link compile}. */
export interface CompileOptions extends ParseOptions {
  /** A cursor position for the on-demand query/example feature. */
  queryLoc?: Loc
  /** Whether to wrap documented definitions in runtime contract checks. */
  insertContracts?: boolean
  /** Whether to run the (optional) scope-check pass, collecting its diagnostics. */
  scopeCheck?: boolean
}

/** The result of compilation: the lowered program (absent on a fatal parse error) and any diagnostics. */
export interface CompileResult {
  prog?: S.Prog
  diagnostics: ScamperDiagnostic[]
}

/** A CompileResult from a query compile, additionally carrying the reported range. */
export interface QueryCompileResult extends CompileResult {
  queriedRange?: Range
}

/**
 * Compiles source to a lowered LPM program: parse, optional scope check,
 * optional contract insertion, expand, and lower.
 * @returns the lowered program (absent on a fatal parse error) and any
 *          diagnostics; the caller decides, from the diagnostics, whether to run
 */
export async function compile(
  src: string,
  opts: CompileOptions & { queryLoc: Loc },
): Promise<QueryCompileResult>
export async function compile(
  src: string,
  opts?: CompileOptions,
): Promise<CompileResult>
export async function compile(
  src: string,
  opts: CompileOptions = {},
): Promise<CompileResult | QueryCompileResult> {
  const {
    queryLoc,
    insertContracts = false,
    scopeCheck = false,
    allowInternalNames = false,
  } = opts

  const parsed = queryLoc
    ? tokenizeAndParse(src, queryLoc, { allowInternalNames })
    : tokenizeAndParse(src, undefined, { allowInternalNames })
  const diagnostics = [...parsed.diagnostics]
  if (parsed.program === undefined) {
    return queryLoc ? { queriedRange: undefined, diagnostics } : { diagnostics }
  }
  const program = parsed.program

  // Scope checking is an optional pass (CLI --check); it only collects
  // diagnostics and never blocks lowering -- callers decide, from the
  // returned diagnostics, whether to run.
  if (scopeCheck) {
    await scopeCheckProgram(diagnostics, expandProgram(program))
  }

  // Lowering/codegen
  const contracted = insertContracts
    ? contractProgram(diagnostics, program)
    : program
  const prog = lowerProgram(expandProgram(contracted))
  return queryLoc
    ? { prog, queriedRange: (parsed as QueryParseResult).queriedRange, diagnostics }
    : { prog, diagnostics }
}

/** A {@link Recording} lowered to a program that can run. */
export type CompiledRecording = Omit<Recording, 'prog'> & { prog: S.Prog }

/**
 * Compiles the program that records every value of the smallest expression
 * covering `range`; see `recordingProgram`. Like {@link compileExamples}, it
 * inserts no contracts, so what is recorded is what the Run button runs.
 * @param example which of the function's `@example`s to run
 * @returns the recording, or the diagnostics saying why there is none
 */
export function compileRecording(
  src: string,
  range: Range,
  example = 0,
): { recording?: CompiledRecording; diagnostics: ScamperDiagnostic[] } {
  const { program, diagnostics } = tokenizeAndParse(src)
  if (program === undefined) return { diagnostics }
  const result = recordingProgram(program, range, example)
  if (!result.ok) return { diagnostics: result.diagnostics }
  const prog = lowerProgram(expandProgram(result.recording.prog))
  return { recording: { ...result.recording, prog }, diagnostics: [] }
}

/** One `@example` line, lowered to a program that checks it. */
export interface CompiledExample {
  /** The comment line the example is on -- where its mark is drawn. */
  range: Range
  /** The file, followed by a report of what the call and the example produce. */
  prog: S.Prog
}

/**
 * Compiles one checking program per `@example` line in `src` (issue #374).
 *
 * Separate from {@link compile} rather than an option on it: compiling gives
 * one program back and this gives N. Contracts are deliberately not inserted,
 * so an example is checked against the same code the Run button runs.
 * @returns a program per example (none if `src` does not parse) and the parse
 *          diagnostics
 */
export function compileExamples(src: string): {
  examples: CompiledExample[]
  diagnostics: ScamperDiagnostic[]
} {
  const { program, diagnostics } = tokenizeAndParse(src)
  if (program === undefined) {
    return { examples: [], diagnostics }
  }
  const examples = collectExamples(program).map((check) => ({
    range: check.range,
    prog: lowerProgram(expandProgram(mkCheckProgram(program, check))),
  }))
  return { examples, diagnostics }
}

/**
 * How many statements `src` holds.
 *
 * Counted before expansion, not after: `(struct point (x y))` is one statement
 * to write and four to run, and a place that allows one statement has to mean
 * the one that was written.
 *
 * What the REPL's prompt and a notebook's cells are checked against -- each
 * holds one statement, and both say so in their own words (#399, #410).
 *
 * @returns the count, or undefined if `src` does not parse at all, which is
 *          somebody else's error to report.
 */
export function countStatements(src: string): number | undefined {
  return tokenizeAndParse(src).program?.length
}

export function mkInitialEnv(): S.Env {
  return S.Env.empty.
    // eslint-disable-next-line @typescript-eslint/no-non-null-assertion
    extendWithImport('runtime', builtinLibs.get('runtime')!).
    // eslint-disable-next-line @typescript-eslint/no-non-null-assertion
    extendWithImport('prelude', builtinLibs.get('prelude')!)
}
