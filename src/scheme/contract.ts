import { ContractSpec, ordinal, PredSpec, Range } from '../lpm'
import * as A from './ast.js'
import { mkDiagnostic, ScamperDiagnostic } from './diagnostic.js'
import {
  FunctionDoc,
  parseFunctionDocFromComments,
  Pred,
} from './docstring/docstring.js'
import { Param } from './docstring/param.js'

// Adapted from the (now-removed) LPM-bytecode version of this idea in
// src/lpm/contract/util.ts: that version generated the check directly as
// LPM ops, referencing the wrapped function by name (`U.mkVar(fn)`) from
// inside its own replacement -- which, once spliced back in under that same
// name, would have recursed into itself instead of the original. Doing this
// as a source-to-source AST pass instead lets the wrapper close over the
// original value via an ordinary `let` before the `define` shadows it.

const contractTargetName = '##contract-target##'
const contractedName = '##contracted##'

/**
 * The bare name of a simple `var` predicate with any trailing `?` stripped,
 * e.g. `pair?` ~> "pair", `nonempty-list?` ~> "nonempty-list". Used to render
 * the disjuncts of an `(or/p ...)` predicate without an article.
 */
function predBareName(pred: A.Identifier): string {
  return pred.name.endsWith('?') ? pred.name.slice(0, -1) : pred.name
}

/**
 * The letters whose *names* begin with a vowel sound, so an initialism starting
 * with one takes "an": `rgb` is read "ar-gee-bee", hence "an rgb".
 */
const vowelSoundLetters = 'aefhilmnorsx'

/**
 * @returns "a" or "an" for `name`, by how the name is said rather than how it
 *          is spelled. A first hyphen-separated segment with no vowel in it is
 *          not a pronounceable word, so it is read letter by letter and the
 *          article follows that first letter's *name* -- which is what makes
 *          `rgb?`, `rgb-component?`, `hsv?` and `html?` read "an" (#634). A
 *          name that is a word follows the ordinary spelling rule, so `list?`
 *          stays "a list" even though the letter L is said "el".
 */
function articleFor(name: string): string {
  const isInitialism = !/[aeiouy]/i.test(name.split('-')[0])
  const first = name[0].toLowerCase()
  return (isInitialism ? vowelSoundLetters : 'aeiou').includes(first)
    ? 'an'
    : 'a'
}

/**
 * @returns `name` in the plural, by the regular English rule -- enough for
 *          every predicate the library names, from "pairs" to "matches".
 */
function pluralise(name: string): string {
  return /(?:s|x|z|ch|sh)$/i.test(name) ? `${name}es` : `${name}s`
}

/**
 * @returns the bare names of `pred`'s disjuncts if it is an `(or/p p1 ... pk)`
 *          over simple `var` predicates, else undefined.
 */
function orDisjuncts(pred: Pred): string[] | undefined {
  if (pred.tag === 'id') { return undefined }
  const args = pred.args
  return pred.head.name === 'or/p' && args.length > 0 && args.every(A.isVar)
    ? args.map(predBareName)
    : undefined
}

/** `["a", "b", "c"]` ~> "a, b, or c" -- an Oxford join. */
function joinAlternatives(names: string[]): string {
  if (names.length === 1) { return names[0] }
  if (names.length === 2) { return `${names[0]} or ${names[1]}` }
  return `${names.slice(0, -1).join(', ')}, or ${names[names.length - 1]}`
}

/**
 * A short, human-readable description of a predicate, suitable for embedding
 * in an "expected ..." contract violation message, e.g. `number?` ~> `a
 * number`, `integer?` ~> `an integer`. An `(or/p p1 ... pk)` predicate over
 * simple `var` disjuncts renders as `p1, ..., or pk` (Oxford join, no leading
 * article), e.g. `(or/p pair? nonempty-list?)` ~> "pair or nonempty-list", and
 * `(list-of p)` as "a list of ps". A predicate that is neither is rendered as
 * its own source.
 */
function describePred(pred: Pred): string {
  if (pred.tag !== 'id') {
    const args = pred.args
    const disjuncts = orDisjuncts(pred)
    if (disjuncts !== undefined) { return joinAlternatives(disjuncts) }
    // `(list-of p)` is the only combinator a parameter is declared with, and
    // the fall-through below reads badly for it: "a value matching
    // `(list-of pair?)`" hands a student the predicate's source where "a list
    // of pairs" says the same thing in their own words (#634).
    if (pred.head.name === 'list-of' && args.length === 1) {
      const elem = args[0]
      const elemDisjuncts = orDisjuncts(elem)
      if (elemDisjuncts !== undefined) {
        return `a list of ${joinAlternatives(elemDisjuncts.map(pluralise))}`
      }
      if (A.isVar(elem)) {
        return `a list of ${pluralise(predBareName(elem))}`
      }
    }
    return `a value matching \`${A.expToString(pred)}\``
  }
  const name = predBareName(pred)
  return `${articleFor(name)} ${name}`
}

/**
 * Builds `(string-append "expected " descPred [" as the Nth argument"],
 * ", received " (##typeOf## argVar))`. Written in terms of ordinary
 * prelude/runtime calls (rather than a host closure) so the result is ordinary
 * Scamper source.
 *
 * @param position the argument's ordinal. mkCheckChain names one on every
 *        fixed and optional parameter (#606), so `undefined` -- which drops
 *        the phrase -- is only what a caller that did not want one would pass.
 */
function mkErrorMsg(
  descPred: string,
  argVar: string,
  position: string | undefined,
  range: Range,
): A.Exp {
  const expected =
    position === undefined
      ? `expected ${descPred}`
      : `expected ${descPred} as the ${position} argument`
  return A.mkApp(
    A.mkId('string-append', range),
    [
      A.mkLit(expected, range),
      A.mkLit(', received ', range),
      A.mkApp(A.mkId('##typeOf##', range), [A.mkId(argVar, range)], range),
    ],
    range,
  )
}

/**
 * Builds `(string-append "expected every value of restVar to be " descPred)`
 * -- the rest-parameter analog of mkErrorMsg. There's no single culprit
 * value to report a "received ..." clause for (all-satisfy? only reports
 * pass/fail, not which element failed), so this is intentionally simpler.
 */
function mkRestErrorMsg(descPred: string, restVar: string, range: Range): A.Exp {
  return A.mkApp(
    A.mkId('string-append', range),
    [
      A.mkLit(`expected every value of ${restVar} to be `, range),
      A.mkLit(descPred, range),
      A.mkLit(', but at least one was not', range),
    ],
    range,
  )
}

/**
 * Builds the call to the (let-bound) original function once every check has
 * passed. For a fixed-arity function this is just `(##contract-target##
 * x1 ... xk)`. When there's also a rest parameter, the fixed args and the
 * rest list have to be combined into a single list first (via nested cons,
 * innermost-out) and spread into the call via an inline `ap-spread` (the
 * internal `##ap-spread##` form; see codegen), since Ap's bytecode always has
 * a compile-time-fixed argument count -- there's no way to statically emit
 * "call with N args" when N (the rest list's length) is only known at
 * runtime. An inline ap-spread keeps a raised error attributed to this
 * contract-wrapper frame rather than to the user-facing `apply` closure.
 */
function mkTargetCall(
  params: Param[],
  restParam: Param | undefined,
  range: Range,
): A.Exp {
  if (!restParam) {
    return A.mkApp(
      A.mkId(contractTargetName, range),
      params.map((p) => A.mkId(p.name, range)),
      range,
    )
  }
  const combined = params.reduceRight<A.Exp>(
    (acc, p) =>
      A.mkApp(A.mkId('cons', range), [A.mkId(p.name, range), acc], range),
    A.mkId(restParam.name, range),
  )
  return A.mkApp(
    A.mkId('##ap-spread##', range),
    [A.mkId(contractTargetName, range), combined],
    range,
  )
}

/**
 * Builds a cascading if-chain that checks each param against its documented
 * predicate before invoking the (let-bound) original function, e.g. for
 * params `[{name: "x", predicate: number?}, {name: "y", predicate: string?}]`:
 *
 *   (if (number? x)
 *       (if (string? y)
 *           (##contract-target## x y)
 *           (error "expected a string, received ..."))
 *       (error "expected a number, received ..."))
 *
 * A predicate is applied as `(predicate argVar)` regardless of whether it's
 * a simple identifier (`number?`) or a derived predicate application
 * (`(list-of number?)`) -- both are valid expressions in operator position,
 * so no special-casing is needed between the two.
 *
 * The optional params' checks follow the fixed params', each skipped when its
 * argument is void -- the caller left it out. If a rest parameter is present,
 * one more check is appended after those: `(all-satisfy? restPred restVar)`.
 *
 * Each message names the offending argument's position (#606), uniformly --
 * including on a one-parameter function, where there is nothing to
 * disambiguate. One rule with no exception to explain was judged worth the
 * four extra words on `(car 5)`.
 *
 * `fnName` is the documented definition's own name, passed to `##error##` as
 * the party to blame so the failure reads `(car) expected ...` rather than
 * `(error) expected ...` (#633). It is the procedure whose promise was broken,
 * and the one name in the message a student can go and look up.
 */
function mkCheckChain(
  params: Param[],
  optParams: Param[],
  restParam: Param | undefined,
  fnName: string,
  range: Range,
): A.Exp {
  const targetCall = mkTargetCall([...params, ...optParams], restParam, range)

  const restCheck: A.Exp = restParam
    ? A.mkIf(
        A.mkApp(
          A.mkId('all-satisfy?', range),
          [restParam.predicate, A.mkId(restParam.name, range)],
          range,
        ),
        targetCall,
        A.mkApp(
          A.mkId('##error##', range),
          [
            mkRestErrorMsg(describePred(restParam.predicate), restParam.name, range),
            A.mkLit(fnName, range),
          ],
          range,
        ),
        range,
      )
    : targetCall

  // An optional parameter is void when the caller left it out, and a value
  // that has to satisfy the predicate when they did not. Nesting the two
  // tests as `(if (if (##voidQ## x) #t (pred x)) ...)` keeps the continuation
  // written once, where `or` over the pair would duplicate it per parameter.
  const optChecks = optParams.reduceRight<(next: A.Exp) => A.Exp>(
    (rest, { name, predicate }, i) =>
      (next) =>
        A.mkIf(
          A.mkIf(
            A.mkApp(A.mkId(voidQName, range), [A.mkId(name, range)], range),
            A.mkLit(true, range),
            A.mkApp(predicate, [A.mkId(name, range)], range),
            range,
          ),
          rest(next),
          A.mkApp(
            A.mkId('##error##', range),
            [
              mkErrorMsg(describePred(predicate), name, ordinal(params.length + i), range),
              A.mkLit(fnName, range),
            ],
            range,
          ),
          range,
        ),
    (next) => next,
  )

  const checkAt = (i: number): A.Exp => {
    if (i === params.length) {
      return optChecks(restCheck)
    }
    const { name, predicate } = params[i]
    return A.mkIf(
      A.mkApp(predicate, [A.mkId(name, range)], range),
      checkAt(i + 1),
      A.mkApp(
        A.mkId('##error##', range),
        [
          mkErrorMsg(describePred(predicate), name, ordinal(i), range),
          A.mkLit(fnName, range),
        ],
        range,
      ),
      range,
    )
  }
  return checkAt(0)
}

/**
 * The internal bindings the generated wrapper uses to take the optional
 * parameters off its own rest parameter. They are internal, and separate from
 * the prelude functions that would otherwise do the job, so that a documented
 * parameter named `car` or `void?` cannot change what its own function does on
 * every call -- see src/lib/runtime.scm.
 */
const optsName = '##opts##'
const optArgName = '##optArg##'
const optRestName = '##optRest##'
const checkArityName = '##checkArity##'
const voidQName = '##voidQ##'

/**
 * Wraps `body` in the bindings that take the optional parameters, in order,
 * off the wrapper lambda's rest parameter: each one is that argument, or void
 * once the caller's arguments run out. A signature with no optional parameters
 * gets no bindings and no rest parameter of its own, so it lowers exactly as
 * before.
 *
 * Whatever follows the last optional is the declared rest parameter, if the
 * signature has one; if it does not, anything left over is an arity error,
 * since the wrapper's own rest parameter is what let those arguments through.
 */
function mkOptBindings(
  numRequired: number,
  optParams: Param[],
  restParam: Param | undefined,
  body: A.Exp,
  range: Range,
): A.Exp {
  const opts = () => A.mkId(optsName, range)
  const numOpts = optParams.length
  let inner = restParam
    ? A.mkLet(
        [
          {
            pat: A.mkId(restParam.name, range),
            value: A.mkApp(
              A.mkId(optRestName, range),
              [opts(), A.mkLit(numOpts, range)],
              range,
            ),
          },
        ],
        body,
        range,
      )
    : A.mkBegin(
        [
          A.mkApp(
            A.mkId(checkArityName, range),
            [opts(), A.mkLit(numOpts, range), A.mkLit(numRequired, range)],
            range,
          ),
          body,
        ],
        range,
      )
  for (let i = numOpts - 1; i >= 0; i--) {
    inner = A.mkLet(
      [
        {
          pat: A.mkId(optParams[i].name, range),
          value: A.mkApp(
            A.mkId(optArgName, range),
            [opts(), A.mkLit(i, range)],
            range,
          ),
        },
      ],
      inner,
      range,
    )
  }
  return inner
}

/**
 * @returns `pred` as data for a native check, or undefined for a shape that
 *          check does not handle. `or/p` and `list-of` are taken to be
 *          prelude's, as the library means them, even where an importer's own
 *          module shadows them for the wrapper's body (see Env.rehomeExports).
 */
function predSpec(pred: Pred): PredSpec | undefined {
  if (pred.tag === 'id') { return pred.name }
  const args = pred.args.map(predSpec)
  if (!args.every((a): a is PredSpec => a !== undefined)) { return undefined }
  if (pred.head.name === 'or/p' && args.length > 0) { return { or: args } }
  if (pred.head.name === 'list-of' && args.length === 1) { return { listOf: args[0] } }
  return undefined
}

/** @returns every predicate name `spec` mentions. */
const predNames = (spec: PredSpec): string[] =>
  typeof spec === 'string' ? [spec]
  : 'or' in spec ? spec.or.flatMap(predNames)
  : predNames(spec.listOf)

/**
 * @returns what `doc`'s contract checks, as data for a native check (see
 *          lpm/native-contract.ts), or undefined if it cannot be checked
 *          natively: a predicate predSpec does not handle, or one named like a
 *          parameter, which inside the wrapper would mean the argument instead.
 */
function contractSpec(doc: FunctionDoc): ContractSpec | undefined {
  const params = [...doc.params, ...doc.optParams, ...(doc.restParam ? [doc.restParam] : [])]
  const specs = params.map((p) => predSpec(p.predicate))
  if (!specs.every((sp): sp is PredSpec => sp !== undefined)) { return undefined }
  const paramNames = new Set(params.map((p) => p.name))
  if (specs.flatMap(predNames).some((n) => paramNames.has(n))) { return undefined }
  const numFixed = doc.params.length
  const numOpt = doc.optParams.length
  return {
    params: specs.slice(0, numFixed),
    optParams: specs.slice(numFixed, numFixed + numOpt),
    ...(doc.restParam ? { restParam: specs[numFixed + numOpt] } : {}),
  }
}

/**
 * Whether a docstring earns its definition a contract wrapper. Only a
 * signature declaring at least one parameter -- fixed, optional, or rest --
 * has anything to check; see contractStmt's @returns for why each
 * zero-parameter form is left alone.
 */
export function isContracted(doc: FunctionDoc): boolean {
  return (
    doc.params.length > 0 || doc.optParams.length > 0 || doc.restParam !== undefined
  )
}

/**
 * Wraps a define's value in a contract check extracted from its docstring:
 *
 *   (define name expr)
 *
 * becomes
 *
 *   (define name
 *     (let ([##contract-target## expr])
 *       (##contracted## ##contract-target##
 *         (lambda (x1 ... xk [& rest])
 *           <cascading predicate checks, then (##contract-target## x1 ... xk)>)
 *         <spec>)))
 *
 * ##contracted## tags the wrapper with the value it checks, so library code
 * naming this definition reaches that value and skips the checks (see
 * VarHandler). `<spec>` is a literal ContractSpec, from which applyFn checks a
 * call natively and runs the wrapper only to report a violation; it is omitted
 * when the predicates cannot be checked natively (see contractSpec).
 *
 * A signature with optional parameters -- `(substring s start [end])` -- has
 * no fixed arity, so the wrapper takes them through a rest parameter of its
 * own and binds each in turn (mkOptBindings), leaving an unsupplied one void.
 * They are still passed to the wrapped value positionally, so *it* declares
 * them as ordinary parameters: a Javascript primitive receives `undefined`,
 * which is already how Javascript spells "not supplied".
 *
 * A docstring attaches to the definition directly beneath it, so a helper
 * written between a `;;;` block and the function it documents would take that
 * function's contract (#479). A signature naming something other than the
 * definition below it is therefore an *error*, where a docstring that fails to
 * parse is not: a parse failure leaves the function merely uncontracted, while
 * a mismatched name applies a valid contract to the wrong binding, changing
 * what two functions do and reporting nothing.
 *
 * @param diagnostics collects that mismatch, the one thing this pass reports
 * @returns the statement unchanged if it isn't a define, has no docstring,
 *          the docstring fails to parse (a documentation-quality issue, not
 *          a reason to fail compiling -- see ast.ts's Define.docComments),
 *          names a binding other than the one it sits above (reported, and
 *          left unwrapped so the failure degrades to "uncontracted" rather
 *          than "wrongly contracted"), or documents no parameters at all --
 *          fixed, optional, or rest.
 *          That last case is both zero-parameter forms, and each is left
 *          alone for its own reason. A documented *constant* (`pi: number?`)
 *          has to be: wrapping it in a zero-arg thunk would silently turn a
 *          value into something that must be called. A documented *nullary
 *          function* (`(rex-empty) -> rex?`) is left alone by choice -- the
 *          two forms are distinguishable here, via the parsed signature's
 *          `isConstant` (#412, see docstring/signature.ts) -- because its
 *          wrapper would have nothing to check: every check comes from a
 *          parameter, and a signature's return predicate is not checked
 *          anywhere, so wrapping would buy only an arity error on an
 *          over-supplied call (#469). A rest-only signature
 *          (`(rex-concat & xs)`) does carry a predicate to apply, so it is
 *          wrapped even with zero fixed params.
 */
export function contractStmt(
  diagnostics: ScamperDiagnostic[],
  s: A.Stmt,
): A.Stmt {
  // Both a plain define and a define-export bind a documented value that a
  // docstring can describe (the standard library uses define-export -- see
  // src/lib/*.scm), so both are wrapped, preserving the original form.
  if ((s.tag !== 'define' && s.tag !== 'defexport') || !s.docComments) {
    return s
  }
  // A malformed docstring yields `doc: undefined`; a genuine internal error
  // (ICE) is intentionally NOT caught here -- it should surface as a loud
  // failure rather than silently skip contract insertion.
  const { doc } = parseFunctionDocFromComments(s.docComments)
  if (!doc) {
    return s
  }
  // The name is compared before the zero-parameter bail below, so a misplaced
  // *constant* docstring is caught too, even though it would wrap nothing.
  const docName = doc.signature.function.head.name
  if (docName !== s.name.name) {
    diagnostics.push(
      mkDiagnostic('Docstring', 'error',
        `Docstring signature names "${docName}", but the definition below it is "${s.name.name}". A docstring is attached to the definition directly beneath it: move that definition above the docstring block, or correct the name in the signature.`,
        doc.signature.range,
      ),
    )
    return s
  }
  if (!isContracted(doc)) {
    return s
  }
  const checks = mkCheckChain(
    doc.params,
    doc.optParams,
    doc.restParam,
    s.name.name,
    s.range,
  )
  // With optional parameters the wrapper's own rest parameter is what collects
  // them, so the declared rest parameter (if any) is bound from what is left
  // rather than by the lambda itself.
  const hasOpts = doc.optParams.length > 0
  const body = hasOpts
    ? mkOptBindings(
        doc.params.length,
        doc.optParams,
        doc.restParam,
        checks,
        s.range,
      )
    : checks
  const lamRest = hasOpts
    ? A.mkId(optsName, s.range)
    : doc.restParam
      ? A.mkId(doc.restParam.name, s.range)
      : undefined
  // The wrapper is handed to ##contracted## along with the value it checks, so
  // the machine can reach that value directly and skip the checks on a call
  // made from library code (see VarHandler), and with the spec it checks
  // natively, when there is one.
  const spec = contractSpec(doc)
  const wrapped = A.mkLet(
    [{ pat: A.mkId(contractTargetName, s.range), value: s.value }],
    A.mkApp(
      A.mkId(contractedName, s.range),
      [
        A.mkId(contractTargetName, s.range),
        A.mkLam(
          doc.params.map((p) => A.mkId(p.name, s.range)),
          body,
          s.range,
          lamRest,
        ),
        ...(spec ? [A.mkLit(spec, s.range)] : []),
      ],
      s.range,
    ),
    s.range,
  )
  return s.tag === 'define'
    ? A.mkDefine(s.name, wrapped, s.range, s.docComments)
    : A.mkDefineExport(s.name, wrapped, s.range, s.docComments)
}

/** Applies contractStmt to every statement in a program. */
export function contractProgram(
  diagnostics: ScamperDiagnostic[],
  prog: A.Prog,
): A.Prog {
  return prog.map((s) => contractStmt(diagnostics, s))
}
