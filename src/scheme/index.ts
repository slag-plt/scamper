import * as S from '../lpm'
import { Range } from '../lpm'
import { lowerProgram } from './codegen.js'
import { expandProgram } from './expansion.js'
import { ScamperDiagnostic } from './diagnostic.js'
import { scopeCheckProgram } from './scope.js'
import { FiberRaiser } from '../lpm/raiser.js'
import { raiseFiber } from './raise.js'
import { ParseOptions, parseProgramFromSource } from './lezer-bridge.js'
import { Exp, Prog } from './ast.js'
import { Recording, recordingProgram } from './query'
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

/**
 * Parses source to a raw AST.
 * @param opts parse-level knobs; see ParseOptions
 * @returns the program (absent on a fatal parse error) and any diagnostics
 */
export function tokenizeAndParse(
  src: string,
  opts: ParseOptions = {},
): ParseResult {
  const diagnostics: ScamperDiagnostic[] = []
  const program = parseProgramFromSource(diagnostics, src, opts)
  // A parse error leaves no usable program.
  return diagnostics.length > 0 ? { diagnostics } : { program, diagnostics }
}

/** Knobs for {@link compile}. */
export interface CompileOptions extends ParseOptions {
  /** The folder that this file is in, where the files are that it imports; none if omitted. */
  folder?: string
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

/**
 * Compiles source to a lowered LPM program: parse, optional scope check,
 * optional contract insertion, expand, and lower.
 * @returns the lowered program (absent on a fatal parse error) and any
 *          diagnostics; the caller decides, from the diagnostics, whether to run
 */
export async function compile(
  src: string,
  opts: CompileOptions = {},
): Promise<CompileResult> {
  const {
    insertContracts = false,
    scopeCheck = false,
  } = opts

  const parsed = tokenizeAndParse(src, { folder: '', ...opts })
  const diagnostics = [...parsed.diagnostics]
  if (parsed.program === undefined) {
    return { diagnostics }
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
  return { prog, diagnostics }
}

/** A {@link Recording} lowered to a program that can run. */
export type CompiledRecording = Omit<Recording, 'prog'> & { prog: S.Prog }

/**
 * Compiles the program that records every value of the smallest expression
 * covering `range`; see `recordingProgram`. Like {@link compileExamples}, it
 * inserts no contracts, so what is recorded is what the Run button runs.
 * @param example which of the function's `@example`s to run
 * @param folder the folder that the program is in
 * @returns the recording, or the diagnostics saying why there is none
 */
export function compileRecording(
  src: string,
  range: Range,
  example = 0,
  folder = '',
): { recording?: CompiledRecording; diagnostics: ScamperDiagnostic[] } {
  const { program, diagnostics } = tokenizeAndParse(src, { folder })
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
 * @param folder the folder that the program is in
 * @returns a program per example (none if `src` does not parse) and the parse
 *          diagnostics
 */
export function compileExamples(src: string, folder = ''): {
  examples: CompiledExample[]
  diagnostics: ScamperDiagnostic[]
} {
  const { program, diagnostics } = tokenizeAndParse(src, { folder })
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
 * What the REPL's prompt is checked against: an entry holds one statement
 * (#399).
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
    extendWithImport(builtinLibs.get('runtime')!).
    // eslint-disable-next-line @typescript-eslint/no-non-null-assertion
    extendWithImport(builtinLibs.get('prelude')!)
}
