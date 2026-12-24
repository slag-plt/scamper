// Every contracted library binding, checked natively and by its wrapper (#734).
//
// applyFn checks a call to a contract wrapper natively and runs the wrapper's
// own Scheme body only to report a violation. Nothing a student sees may
// depend on which of the two decided, so this runs the same calls through both
// and requires the same output: values, and errors with their message, source
// and range.
//
// The wrapped value is replaced by a stub that answers the arguments it was
// handed, so the comparison includes exactly what reaches it (optionals padded
// with void, the rest spread) and no native can hang or touch the world. The
// native path's copy calls a *second* stub from its body, so a call the native
// check wrongly refuses shows up as "fell back" rather than passing unnoticed:
// the fallback is exact, but it is the slow path this work exists to skip.
import { beforeAll, describe, expect, test } from 'vitest'
import * as L from '../../src/lpm'
import * as S from '../../src/scheme'
import { Fiber } from '../../src/lpm/fiber'
import { runFiberOnScheduler } from '../../src/lpm/run'
import { compileContract, resolveNative } from '../../src/lpm/native-contract'
import { builtinLibs } from '../../src/lib'
import { localBackend, setBackend } from '../../src/fs'
import { MockFileSystem } from '../stubs/mock-file-system'
import {
  HELPERS,
  SAMPLE_FILE,
  SAMPLE_FILE_CONTENTS,
  argsFor,
  key,
  lookup,
} from './contract-samples'
import { DocumentedBinding, contractedBindings } from './library-bindings'

/** The name a wrapper's body calls the value it guards by (scheme/contract.ts). */
const TARGET = '##contract-target##'

/** What the binding under test is called in each program, shadowing nothing. */
const SUBJECT = 'contract-subject'

/**
 * Values tried at every argument position. One or more is wrong for each, and
 * the list is wrong for a list-of only at its second element.
 */
const WRONG = ['"x"', '0', 'null', '#t', '(list 0 "x")']

/** Stands in for the wrapped value: answers the arguments it was handed. */
const answer = L.nameFn('answer', (...args: L.Value[]): L.Value => args)

/** Reached only when the native check deferred a call to the wrapper's body. */
const fellBack = L.nameFn('fellBack', (...args: L.Value[]): L.Value => ['fell back', ...args])

/** A wrapped value that fails, raising an error with no source or range. */
const failing = L.nameFn('failing', (): L.Value => {
  throw new L.ScamperError('Runtime', 'the wrapped value failed')
})

/**
 * The environment a program calling `b` runs in: its module and that module's
 * helpers imported, in that order, as contracts.test.ts does.
 */
function envFor(b: DocumentedBinding): L.Env {
  const modules = [...(lookup(HELPERS, b.module) ?? []), b.module].filter(
    (m) => m !== 'prelude',
  )
  return modules.reduce((env, m) => {
    const lib = builtinLibs.get(m)
    if (lib === undefined) throw new Error(`no library ${m}`)
    return env.extendWithImport(lib)
  }, S.mkInitialEnv())
}

/** `b`'s wrapper as a program sees it, or undefined if it has none. */
function wrapperOf(b: DocumentedBinding, env: L.Env): L.Closure | undefined {
  const r = env.lookup(b.name)
  return r.found && r.slot !== L.HOLE && L.isClosure(r.slot) && r.slot.contractTarget !== undefined
    ? r.slot
    : undefined
}

/**
 * `scope` with every {@link TARGET} in it or around it bound to `v`: a copy
 * of each scope that changes, and of those inside it, sharing the rest.
 */
function rebindTarget(scope: L.Scope | undefined, v: L.Value): L.Scope | undefined {
  if (scope === undefined) return undefined
  const parent = rebindTarget(scope.parent, v)
  const i = scope.indexOf(TARGET)
  if (i < 0 && parent === scope.parent) return scope
  return new L.Scope(
    scope.names,
    scope.values.map((x, j) => (j === i ? v : x)),
    parent,
  )
}

/** `w` with the value its body calls through {@link TARGET} replaced by `v`. */
function withBodyTarget(w: L.Closure, v: L.Value): L.Closure {
  const scope = rebindTarget(w.scope, v)
  if (scope === w.scope) {
    throw new Error(`${w.name ?? '?'} has no ${TARGET} in scope`)
  }
  return { ...w, scope }
}

/** `w` checked natively, guarding `v`. */
const nativeCopy = (w: L.Closure, v: L.Value): L.Closure => ({
  ...withBodyTarget(w, fellBack),
  contractTarget: v,
  nativeCheck: undefined,
})

/** `w` checked by its Scheme body alone, guarding `v`. */
const wrapperCopy = (w: L.Closure, v: L.Value): L.Closure => ({
  ...withBodyTarget(w, v),
  contractTarget: v,
  contract: undefined,
  nativeCheck: undefined,
})

/** `xs` with its `i`th element replaced by `x`. */
const replaceAt = (xs: string[], i: number, x: string): string[] =>
  xs.map((y, j) => (j === i ? x : y))

/**
 * The argument lists to call `b` with, from `base`, a valid one: every
 * optional and none, each optional void, the rest at two widths, a wrong value
 * at each position and in a second rest slot, and one argument too few and
 * too many.
 */
function callsFor(b: DocumentedBinding, base: string[]): string[][] {
  const numFixed = b.doc.params.length
  const numOpt = b.doc.optParams.length
  const hasRest = b.doc.restParam !== undefined
  const optPositions = [...Array(numOpt).keys()]
    .map((j) => numFixed + j)
    .filter((i) => i < base.length)
  return [
    base,
    ...(numOpt > 0 || hasRest ? [base.slice(0, numFixed)] : []),
    ...optPositions.map((i) => replaceAt(base, i, 'void')),
    ...(hasRest ? [[...base, ...base.slice(numFixed + numOpt)]] : []),
    ...base.flatMap((_, i) => WRONG.map((bad) => replaceAt(base, i, bad))),
    ...(hasRest ? WRONG.map((bad) => [...base, bad]) : []),
    ...(numFixed > 0 ? [base.slice(0, numFixed - 1)] : []),
    ...(hasRest ? [] : [[...base, '0']]),
  ]
}

/**
 * Runs `src` with {@link SUBJECT} bound to `subject`, returning what it logged:
 * values, and errors as toString gives them, with message, source, module and
 * range.
 */
async function run(env: L.Env, subject: L.Closure, src: string): Promise<L.Value[]> {
  const { prog, diagnostics } = await S.compile(src)
  expect(diagnostics.map((d) => d.message)).toEqual([])
  if (prog === undefined) throw new Error('no program')
  const out = new L.LoggingChannel()
  await runFiberOnScheduler(
    new Fiber(prog, env.extendWithTopLevel([SUBJECT, subject])),
    { out, err: out },
  )
  return out.log
}

const BINDINGS = contractedBindings()
const MODULES = [...new Set(BINDINGS.map((b) => b.module))]

beforeAll(async () => {
  // As in contracts.test.ts: a sample that reads a file reads this one.
  const fs = await MockFileSystem.create()
  await fs.saveFile(SAMPLE_FILE, SAMPLE_FILE_CONTENTS)
  setBackend(localBackend(fs))
})

/**
 * Contracted bindings checked by their Scheme wrapper on every call, each with
 * the reason. Only natives, and or/p and list-of over natives, check natively.
 */
const NOT_NATIVE = new Map<string, string>([
  ['image:image->pixels', 'image? is written in Scheme'],
  ['tree:node', 'binary-tree? is written in Scheme'],
  ['tree:binary-tree', 'binary-tree? is written in Scheme'],
])

test('every contracted binding is checked natively, or is on NOT_NATIVE', () => {
  const notNative = BINDINGS.filter((b) => {
    const w = wrapperOf(b, envFor(b))
    const home = w?.home
    return (
      w?.contract === undefined ||
      home === undefined ||
      compileContract(w.contract, (name) => resolveNative(home.topLevelEnv, name)) === undefined
    )
  }).map(key)
  expect(
    notNative,
    'these run their slow Scheme wrapper on every call -- use a native predicate, or add them to NOT_NATIVE',
  ).toEqual([...NOT_NATIVE.keys()])
})

describe.each(MODULES)('%s: native checks agree with the wrapper', (module) => {
  const bindings = BINDINGS.filter((b) => b.module === module && !NOT_NATIVE.has(key(b)))

  test.each(bindings.map((b) => [key(b), b] as const))('%s', async (_k, b) => {
    const { args } = argsFor(b)
    // No sample satisfies `context?` without Web Audio; contracts.test.ts
    // already records these, and wrong values alone still exercise the check.
    const base = args ?? allWrong(b)
    const env = envFor(b)
    const w = wrapperOf(b, env)
    if (w === undefined) throw new Error(`${key(b)} has no wrapper`)
    const src = callsFor(b, base)
      .map((xs) => `(${[SUBJECT, ...xs].join(' ')})`)
      .join('\n')
    const native = await run(env, nativeCopy(w, answer), src)
    expect(native.filter((l) => typeof l === 'string' && l.includes('fell back'))).toEqual([])
    expect(native).toEqual(await run(env, wrapperCopy(w, answer), src))
    // A failure of the wrapped value itself names the binding and its call.
    const call = `(${[SUBJECT, ...base].join(' ')})`
    expect(await run(env, nativeCopy(w, failing), call)).toEqual(
      await run(env, wrapperCopy(w, failing), call),
    )
  })
})

/** An argument list for `b` with no valid sample: the first wrong value throughout. */
function allWrong(b: DocumentedBinding): string[] {
  const n = b.doc.params.length + b.doc.optParams.length + (b.doc.restParam ? 1 : 0)
  return Array<string>(n).fill(WRONG[0])
}
