// Converts a Lezer parse tree (from generated/parser.ts, built off syntax.grammar)
// directly into the same A.Prog/A.Stmt/A.Exp/A.Pat shapes that the old
// reader.ts/parser.ts pipeline used to build. This lets
// expansion.ts/scope.ts/codegen.ts stay untouched: they only ever see the
// ast.ts contract, never the parser that produced it.
import type { SyntaxNode, Tree } from '@lezer/common'
import { resolveName } from '../fs/fs.js'
import MessageRenderer from '../lpm/renderers/message.js'
import * as A from './ast.js'
import { parser } from './generated/parser.js'
import * as L from '../lpm/index.js'
import { ScamperDiagnostic, mkDiagnostic } from './diagnostic.js'
import {
  parseCharLiteral,
  parseNumberLiteral,
  parseStringLiteral,
} from './literals.js'
import { readForms, whatIsWrong, type Part } from './malformed.js'
import { repairBrackets, type Stretch } from './repair.js'
import { reservedWords } from './reserved-words.js'
import { pairs } from './util.js'

///// Source position bookkeeping ////////////////////////////////////////////////

function computeLineStarts(src: string): number[] {
  const starts = [0]
  for (let i = 0; i < src.length; i++) {
    if (src[i] === '\n') {
      starts.push(i + 1)
    }
  }
  return starts
}

function locOf(offset: number, lineStarts: number[]): L.Loc {
  let lo = 0
  let hi = lineStarts.length - 1
  while (lo < hi) {
    const mid = (lo + hi + 1) >> 1
    if (lineStarts[mid] <= offset) {
      lo = mid
    } else {
      hi = mid - 1
    }
  }
  return L.mkLoc(lo + 1, offset - lineStarts[lo] + 1, offset)
}

class Ctx {
  // How many enclosing `#(...)` forms we are inside. Drives the `%`-identifier
  // rules in identifierName: a `%` identifier is legal only at depth > 0, and a
  // `#(...)` nested at depth > 0 is rejected (see the AnonFn case in
  // expFromNode).
  public anonFnDepth = 0

  constructor(
    /** The source as it was written, which every range is an offset into. */
    private readonly src: string,
    private readonly lineStarts: number[],
    /** What was parsed: a stretch of `src` that was repaired, or all of it. */
    private readonly parsed: Stretch,
    public diagnostics: ScamperDiagnostic[],
    // See ParseOptions.allowInternalNames.
    public allowInternalNames = false,
    /** See ParseOptions.folder. */
    public readonly folder?: string,
  ) {}

  // N.B., reader.ts's ranges are inclusive on the end position (it points at
  // the last character of the token/span, not one past it -- see the "puffed
  // up by 1" comment in linter.ts that compensates for this when talking to
  // CodeMirror). Lezer's node.to is exclusive, so it's adjusted back by one
  // here to match reader.ts's convention exactly.
  //
  // A form closed by a repair ends where its bracket was put, which is past the
  // last character of `src` when that is the end of the file. That is what puts
  // a caret waiting there inside the form.
  range(node: SyntaxNode): L.Range {
    return this.rangeOf(
      this.parsed.toSource(node.from),
      this.parsed.toSource(Math.max(node.from, node.to - 1)),
    )
  }

  /** The range of `node` to underline: only text, not the space a repair took in. */
  errorRange(node: SyntaxNode): L.Range {
    const { begin, end } = this.range(node)
    const last = Math.max(0, this.src.slice(0, end.idx + 1).trimEnd().length - 1)
    return this.rangeOf(Math.min(begin.idx, last), last)
  }

  /** `node` as it was written, before any repair. */
  written(node: SyntaxNode): string {
    const { begin, end } = this.errorRange(node)
    return this.src.slice(begin.idx, end.idx + 1)
  }

  /** Whether `node` is a form whose closing bracket had to be added. */
  isUnclosed(node: SyntaxNode): boolean {
    return this.parsed.unclosed.includes(this.parsed.toSource(node.from))
  }

  /** Reports an error at `node`. */
  report(node: SyntaxNode, message: string): void {
    this.diagnostics.push(
      mkDiagnostic('Parse', 'error', message, this.errorRange(node)),
    )
  }

  /** The range from `begin` to `end`, both offsets in `src` and both included. */
  rangeOf(begin: number, end: number): L.Range {
    return L.mkRange(locOf(begin, this.lineStarts), locOf(end, this.lineStarts))
  }

  // Read at most once, as there can be many that are malformed, and mostly there are none.
  private forms?: Map<number, Part>

  /** The parts of the form that starts where `node` does. */
  formAt(node: SyntaxNode): Part | undefined {
    this.forms ??= readForms(this.parsed.text)
    return this.forms.get(node.from)
  }

  /** `node` as it was parsed. */
  text(node: SyntaxNode): string {
    return this.parsed.text.slice(node.from, node.to)
  }
}

// Collects a node's meaningful children for AST construction. LineComment is a
// @skip token, so Lezer may attach one anywhere between other children -- e.g.
// an inline comment inside an application, (+ 1 ; note\n 2). Comments carry no
// AST meaning here (docstrings are recovered separately via prevSibling, see
// precedingComments), so they're dropped to keep positional access (cs[0], ...)
// and expression-list iteration stable regardless of where a comment lands.
function children(node: SyntaxNode): SyntaxNode[] {
  const result: SyntaxNode[] = []
  let child = node.firstChild
  while (child) {
    if (child.type.name !== 'LineComment') {
      result.push(child)
    }
    child = child.nextSibling
  }
  return result
}

// Node types that exist only to group a form's parts -- see the note in
// syntax.grammar. They carry their own brackets, which is what the indenter
// needs, but they are transparent to this module: every case below descends
// through them.
const GROUPING_NODES = new Set([
  'ArgList',
  'FieldList',
  'Bindings',
  'Binding',
  'CondClause',
  'CondElseClause',
  'MatchClause',
])

/**
 * `cs` with every grouping node followed by its own children, recursively.
 * Error recovery puts the "⚠" *inside* the group, so flattening is what lets
 * {@link reportSyntaxErrors} see it.
 */
function withGroupedChildren(cs: SyntaxNode[]): SyntaxNode[] {
  return cs.flatMap((c) =>
    GROUPING_NODES.has(c.type.name)
      ? [c, ...withGroupedChildren(children(c))]
      : [c],
  )
}

///// Error recovery ///////////////////////////////////////////////////////////

// Lezer always produces a tree, marking what does not parse with an anonymous
// "⚠" error node: an empty one where something is missing, and one around each
// token it skipped. Those are reported on their own (reportSyntaxErrors), so the
// conversions below only have to read past them: they keep every part of a form
// that is there, and put an Unknown where one is not (#804).
//
// What is wrong with a form is said by malformed.ts, if it can tell. Otherwise
// there is a short description of what the form is supposed to look like.
const formDescriptions: Record<string, string> = {
  Lambda: 'lambda expression (a list of parameters and a body)',
  If: 'if expression (a guard, an if-branch, and an else-branch)',
  Let: 'let expression (a list of bindings and a body)',
  Cond: 'cond expression (a list of [test body] branches, optionally ending in [else body])',
  Match: 'match expression (a scrutinee and a list of [pattern body] branches)',
  And: 'and expression',
  Or: 'or expression',
  Begin: 'begin expression (at least one sub-expression)',
  AnonFn: 'anonymous function #(...)',
  Application: 'function application',
  Vector: 'vector literal',
  Obj: 'map literal (an even number of key/value expressions)',
  PApp: 'constructor pattern',
  PVector: 'vector pattern',
  Import: 'import statement (a built-in library name, or a quoted file name)',
  Define: 'define statement (a name and a value)',
  Export: 'export statement (a list of names to export)',
  DefineExport: 'define-export statement (a name and a value)',
  Display: 'display statement (a value to display)',
  Struct: 'struct statement (a name and a list of fields)',
}

function reportSyntaxError(ctx: Ctx, node: SyntaxNode): void {
  if (node.type.isError) {
    ctx.report(node, 'Malformed syntax.')
    return
  }
  const desc =
    formDescriptions[node.type.name] ?? `${node.type.name.toLowerCase()} expression`
  const form = ctx.formAt(node)
  const problem = form && whatIsWrong(form, node.type.name === 'Application')
  ctx.report(node, problem ?? `Malformed ${desc}.`)
}

/**
 * Whether `node` was cut short, which has nothing wrong of its own, only because
 * the last form in it was: a lambda with two bodies ends the define around it.
 */
function isCutShort(node: SyntaxNode, cs: SyntaxNode[]): boolean {
  const last = cs.findLast((c) => !c.type.isError)
  return (
    last?.lastChild?.type.isError === true &&
    last.to === node.to &&
    cs.every((c) => !c.type.isError || c.from === node.to)
  )
}

/**
 * Reports `node`, and each form within it, that has an error directly in it. One
 * that is never closed has been reported as that, and is bound to be unfinished.
 */
function reportSyntaxErrors(ctx: Ctx, node: SyntaxNode): void {
  const cs = withGroupedChildren(children(node))
  const isMalformed = node.type.isError || cs.some((c) => c.type.isError)
  if (isMalformed && !ctx.isUnclosed(node) && !isCutShort(node, cs)) {
    reportSyntaxError(ctx, node)
  }
  for (const c of cs) {
    if (!c.type.isError && !GROUPING_NODES.has(c.type.name)) {
      reportSyntaxErrors(ctx, c)
    }
  }
}

/**
 * A token that error recovery skipped, as opposed to one that is missing. A
 * closing bracket is only the end of something that is.
 */
const isSkipped = (ctx: Ctx, node: SyntaxNode): boolean =>
  node.type.isError && /[^\s)\]}]/.test(ctx.text(node))

const isExpression = (node: SyntaxNode): boolean => node.type.is('Expression')

const isIdentifier = (node: SyntaxNode): boolean => node.type.name === 'Identifier'

/** `node` as an Unknown, holding the expressions among `parts`. */
function unknown(
  ctx: Ctx,
  node: SyntaxNode,
  parts: SyntaxNode[] = children(node),
): A.Unknown {
  return A.mkUnknown(ctx.written(node), expsFromNodes(ctx, parts), ctx.range(node))
}

/** An Unknown for something missing after the last part of `form`. */
function missing(ctx: Ctx, form: SyntaxNode): A.Unknown {
  const { end } = ctx.range(form)
  const last = children(form).findLast((c) => !c.type.isError)
  const from = last === undefined ? end.idx : ctx.range(last).end.idx + 1
  return A.mkUnknown('', [], ctx.rangeOf(Math.min(from, end.idx), end.idx))
}

///// Leaf conversion //////////////////////////////////////////////////////////

// N.B., unlike reader.ts's readSingle (which has to disambiguate a leaf's
// kind by testing its text against a cascade of regexes, since its tokenizer
// lumps every non-bracket, non-string atom into one category), the grammar
// has already done that disambiguation -- Number/String/Boolean/Char are
// distinct node types here, so this just dispatches directly on node.type.name.
//
// N.B., the literal parsers *raise* a malformed literal (a bad character name,
// an unsupported string escape) instead of collecting it, since literals.ts is
// also used where there is no diagnostic list to collect into. This is the one
// place with a list, so the raise is turned back into an ordinary parse
// diagnostic here -- otherwise it escapes the parser entirely and the CLI dies
// with a Node stack trace (#638).
function literal<T extends A.Lit | A.PLit>(
  ctx: Ctx,
  node: SyntaxNode,
  mk: (value: L.Value, range: L.Range) => T,
): T | A.Unknown {
  try {
    return mk(leafValueOrRaise(ctx, node, ctx.text(node)), ctx.range(node))
  } catch (e) {
    // An ICE is a bug in Scamper rather than in the program: not ours to catch.
    if (!(e instanceof L.ScamperError)) {
      throw e
    }
    ctx.report(node, e.message)
    return unknown(ctx, node)
  }
}

function leafValueOrRaise(ctx: Ctx, node: SyntaxNode, text: string): L.Value {
  switch (node.type.name) {
    case 'Number':
      return parseNumberLiteral(text)
    case 'String':
      return parseStringLiteral(text, ctx.range(node))
    case 'Boolean':
      return text === '#t'
    case 'Char':
      return parseCharLiteral(text, ctx.range(node))
    default:
      throw new L.ICE(
        'lezer-bridge.leafValue',
        `Unexpected leaf node: ${node.type.name}`,
      )
  }
}

/** `null` is spelled as an identifier, but denotes the empty-list value. */
const isNullLiteral = (ctx: Ctx, node: SyntaxNode): boolean =>
  node.type.name === 'Identifier' && ctx.text(node) === 'null'

// The special identifiers of the anonymous-function form `#(...)`: `%` (the
// first parameter), `%1`, `%2`, ... (the k-th parameter), and `%&` (the rest
// parameter). Every other `%`-prefixed name is an illegal identifier.
function isPercentId(name: string): boolean {
  return name === '%' || name === '%&' || /^%[1-9][0-9]*$/.test(name)
}

// An *internal* name: `##...##`, the shape expansion and contract insertion
// use for the primitives they inject by reference (`##mkVec##`, `##mkCtorFn##`,
// ...). Only src/lib/runtime.scm may write one -- see identifierName.
function isInternalName(name: string): boolean {
  return name.length > 4 && name.startsWith('##') && name.endsWith('##')
}

// Validates a qualified reference `mod.member` (only reached when allowQualified
// is set -- see identifierName). Each half must be a legal simple name: neither
// a reserved word, nor a `%` identifier (those name a `#(...)` parameter, which
// can't be qualified), nor an internal `##...##` name -- a qualified name
// returns from identifierName before that rule, so `(import runtime r)` plus
// `r.##report##` would otherwise reach an internal through the module (#532).
// Returns the name unchanged, or undefined after reporting.
function qualifiedName(
  ctx: Ctx,
  node: SyntaxNode,
  name: string,
): string | undefined {
  const { qualifier, member } = A.splitQualifiedName(name)
  for (const half of [qualifier, member]) {
    if (reservedWords.includes(half) || half.startsWith('%')) {
      ctx.report(
        node,
        `The qualified name "${name}" is invalid: "${half}" is not a valid name`,
      )
      return undefined
    }
    if (isInternalName(half) && !ctx.allowInternalNames) {
      ctx.report(node, reservedInternalMsg(half))
      return undefined
    }
  }
  return name
}

// The one message for the one rule: `##...##` is Scamper's, wherever it is
// written. The text up to "internal use" is matched by
// test/regressions/literal-hygiene.test.ts.
function reservedInternalMsg(name: string): string {
  return `The identifier "${name}" is reserved for Scamper's internal use and cannot be used in a program`
}

// `allowPercent` is set only for a variable *reference* (see the Identifier
// case in expFromNode); a `%` identifier is legal there (inside a `#(...)`) but
// never as a binder, so every binder call leaves it false. It governs the `%`
// rules alone: the internal-name rule reads no position, since `##...##` may be
// neither bound nor referenced (#532). `allowQualified` is likewise set only for
// a reference: a qualified name (`mod.member`) resolves a binding through an
// imported module and is meaningless in a binder position.
//
// Returns undefined, after reporting why, for a name that cannot be used.
function identifierName(
  ctx: Ctx,
  node: SyntaxNode,
  errorMsg = 'Expected an identifier',
  allowPercent = false,
  allowQualified = false,
): string | undefined {
  const name = ctx.text(node)
  if (reservedWords.includes(name)) {
    ctx.report(
      node,
      `The identifier "${name}" is a reserved word and cannot be used as a variable name`,
    )
    return undefined
  }
  if (node.type.name !== 'Identifier') {
    ctx.report(node, errorMsg)
    return undefined
  }
  if (A.isQualifiedName(name)) {
    if (!allowQualified) {
      ctx.report(
        node,
        `Qualified names (like "${name}") may only be used as variable references, not as a binding name`,
      )
      return undefined
    }
    return qualifiedName(ctx, node, name)
  }
  if (isInternalName(name) && !ctx.allowInternalNames) {
    // Rejected in every position, binder and reference alike (#532). Binding an
    // internal name captures the primitive a derived form expands to, silently
    // changing what `[...]`, `struct`, ... mean; *referring* to one reaches a
    // primitive written for internal callers only -- `##report##` aborts the
    // fiber past `with-handler`, `##contracted##` retags any closure so a
    // library's contract check is skipped. Expansion, contract insertion, and
    // the query/@example paths build their references as AST nodes, which never
    // come through the reader, so denying the shape in source costs them
    // nothing and only runtime.scm -- which defines them -- sets the option.
    ctx.report(node, reservedInternalMsg(name))
    return undefined
  }
  if (name.startsWith('%')) {
    if (!isPercentId(name)) {
      ctx.report(
        node,
        `The identifier "${name}" is invalid: identifiers cannot begin with "%" (only "%", "%1", ..., "%k", and "%&" may, and only inside an anonymous function #(...))`,
      )
      return undefined
    }
    if (!allowPercent) {
      // A binder position: `%` identifiers are the implicit parameters of a
      // `#(...)` and may only be referenced, never bound (binding one would
      // shadow/clash with the parameter it names).
      ctx.report(node, `The identifier "${name}" cannot be used as a binding name`)
      return undefined
    }
    if (ctx.anonFnDepth === 0) {
      ctx.report(
        node,
        `The identifier "${name}" can only be used inside an anonymous function #(...)`,
      )
      return undefined
    }
  }
  return name
}

// As identifierName, but keeps the identifier's own source range alongside its
// text -- this is where each A.Identifier's range gets populated from the parse
// tree. Used everywhere an identifier is a genuine AST node (variable
// references, binders, ...) rather than a plain string (import module names).
function identifier(
  ctx: Ctx,
  node: SyntaxNode,
  errorMsg = 'Expected an identifier',
  allowPercent = false,
  allowQualified = false,
): A.Identifier | undefined {
  const name = identifierName(ctx, node, errorMsg, allowPercent, allowQualified)
  return name === undefined ? undefined : A.mkId(name, ctx.range(node))
}

/** The identifiers among `nodes` that can be used as binding names. */
function identifiers(ctx: Ctx, nodes: SyntaxNode[]): A.Identifier[] {
  return nodes
    .filter(isIdentifier)
    .map((c) => identifier(ctx, c))
    .filter((id) => id !== undefined)
}

///// Comments / docstrings ////////////////////////////////////////////////////

/**
 * The block of comment lines directly above `node`, in source order.
 *
 * "Directly above" is literal: the run stops at the first blank line, and at a
 * comment trailing a line of code. Without that, a run walked back over blank
 * lines and swallowed anything above -- a file header, or the comments on an
 * entirely separate definition -- and since the docstring parser drops every
 * line that is not `;;;` and joins the rest, a `;;;` header ran straight into
 * the first definition's docstring. The result parsed as malformed, so the
 * definition silently lost both its documentation and the contract derived
 * from it.
 *
 * N.B., this only captures the raw comment text/ranges -- it can't fail.
 * Actually parsing this into a FunctionDoc (which can fail on a malformed
 * docstring) is deferred to whoever needs it (see ast.ts's Define.docComments
 * and docstring.ts's parseFunctionDocFromComments), so a malformed docstring
 * never blocks parsing/compiling otherwise-valid code.
 *
 * @returns the comments, or undefined if `node` has none directly above it.
 */
function precedingComments(
  ctx: Ctx,
  node: SyntaxNode,
): A.Comment[] | undefined {
  const comments: A.Comment[] = []
  // The line a comment must sit on to continue the run: the one directly above
  // whatever the run has reached so far.
  let wantedLine = ctx.range(node).begin.line - 1
  let sib = node.prevSibling
  while (sib?.type.name === 'LineComment') {
    const range = ctx.range(sib)
    if (range.begin.line !== wantedLine) {
      // A blank line: the comment belongs to whatever is above it, not here.
      break
    }
    const prev = sib.prevSibling
    if (prev !== null && ctx.range(prev).end.line === range.begin.line) {
      // A comment trailing code -- `(define a 1) ; note` -- annotates that
      // line, not the definition below it.
      break
    }
    comments.unshift({ line: ctx.text(sib), range })
    wantedLine = range.begin.line - 1
    sib = prev
  }
  return comments.length > 0 ? comments : undefined
}

///// Patterns //////////////////////////////////////////////////////////////////

const PATTERN_NODES = new Set([
  'Number',
  'Identifier',
  'String',
  'Boolean',
  'Char',
  'PApp',
  'PVector',
])

const isPattern = (node: SyntaxNode): boolean => PATTERN_NODES.has(node.type.name)

/** The patterns among `nodes`, with an Unknown for each token that was skipped. */
const patsFromNodes = (ctx: Ctx, nodes: SyntaxNode[]): A.Pat[] =>
  nodes
    .filter((c) => isPattern(c) || isSkipped(ctx, c))
    .map((c) => patFromNode(ctx, c))

function patFromNode(ctx: Ctx, node: SyntaxNode): A.Pat {
  if (node.type.isError) {
    return unknown(ctx, node)
  }
  const range = ctx.range(node)
  const cs = children(node)
  switch (node.type.name) {
    case 'Number':
    case 'String':
    case 'Boolean':
    case 'Char':
      return literal(ctx, node, A.mkPLit)

    case 'Identifier': {
      if (isNullLiteral(ctx, node)) {
        return A.mkPLit(null, range)
      }
      const id = identifier(ctx, node, 'Expected a valid constructor name')
      if (id === undefined) return unknown(ctx, node)
      return id.name === '_' ? A.mkPWild(range) : id
    }

    case 'PApp': {
      if (cs.length === 0) {
        return A.mkPLit(null, range)
      }
      const head = identifier(
        ctx,
        cs[0],
        'The first element of a pattern list must be a constructor name',
      )
      if (head === undefined) return unknown(ctx, node)
      return A.mkPCtor(head, patsFromNodes(ctx, cs.slice(1)), range)
    }

    case 'PVector':
      // `[p1 ... pk]`: a vector pattern, whose elements are ordinary
      // sub-patterns -- so `[1 x]` binds `x` rather than matching a literal
      // vector containing the symbol `x` (issue #325).
      return A.mkPVec(patsFromNodes(ctx, cs), range)

    default:
      throw new L.ICE(
        'lezer-bridge.patFromNode',
        `Unexpected pattern node: ${node.type.name}`,
      )
  }
}

///// Expressions //////////////////////////////////////////////////////////////

/** The expressions among `nodes`, with an Unknown for each token that was skipped. */
function expsFromNodes(ctx: Ctx, nodes: SyntaxNode[]): A.Exp[] {
  return nodes
    .filter((c) => isExpression(c) || isSkipped(ctx, c))
    .map((c) => expFromNode(ctx, c))
}

/**
 * Reads the `count` expressions that belong among `nodes`, which are parts of
 * `form`. One that is missing is an Unknown.
 */
function exactly(
  ctx: Ctx,
  count: number,
  form: SyntaxNode,
  nodes: SyntaxNode[],
): A.Exp[] {
  const whole = nodes.filter(isExpression)
  // A token that was skipped is only of use where there is an expression to find.
  const found = expsFromNodes(ctx, whole.length < count ? nodes : whole)
  return Array.from({ length: count }, (_, i) => found.at(i) ?? missing(ctx, form))
}

/** Reads the pattern and expression of `form`, a `[pattern expression]` pair. */
function patAndExp(ctx: Ctx, form: SyntaxNode): [A.Pat, A.Exp] {
  const cs = children(form)
  const first = cs.findIndex((c) => !c.type.isError)
  if (first < 0 || !isPattern(cs[first])) {
    return [missing(ctx, form), exactly(ctx, 1, form, cs)[0]]
  }
  return [
    patFromNode(ctx, cs[first]),
    exactly(ctx, 1, form, cs.slice(first + 1))[0],
  ]
}

function expFromNode(ctx: Ctx, node: SyntaxNode): A.Exp {
  if (node.type.isError) {
    return unknown(ctx, node)
  }
  const range = ctx.range(node)
  const cs = children(node)
  switch (node.type.name) {
    case 'Number':
    case 'String':
    case 'Boolean':
    case 'Char':
      return literal(ctx, node, A.mkLit)

    case 'Identifier': {
      if (isNullLiteral(ctx, node)) {
        return A.mkLit(null, range)
      }
      // A variable reference: the only position where a `%` identifier (a
      // #(...) parameter) or a qualified name (`mod.member`) is permitted.
      return (
        identifier(ctx, node, 'Expected an identifier', true, true) ??
        unknown(ctx, node, [])
      )
    }

    // `??`, the hole (issue #561). Atomic, so its only child is the keyword
    // itself and there is nothing to convert.
    case 'Hole':
      return A.mkHole(range)

    case 'Vector':
      // `[e1 ... ek]`: every element is an ordinary sub-expression, evaluated
      // like any other (issue #325).
      return A.mkVec(expsFromNodes(ctx, cs), range)

    case 'Obj': {
      // `{k1 v1 ... kn vn}`: alternating keys and values, so an odd number of
      // elements leaves a key with no value. The grammar cannot count, so the
      // check lives here.
      const exps = expsFromNodes(ctx, cs)
      if (exps.length % 2 !== 0) {
        if (!cs.some((c) => c.type.isError)) {
          ctx.report(
            node,
            `A map literal must have an even number of expressions (alternating keys and values), but this one has ${exps.length.toString()}`,
          )
        }
        exps.push(missing(ctx, node))
      }
      return A.mkObj(
        pairs(exps).map(([key, value]) => ({ key, value })),
        range,
      )
    }

    case 'Lambda': {
      const argList = cs.find((c) => c.type.name === 'ArgList')
      const argNodes = argList === undefined ? [] : children(argList)
      const amp = argNodes.findIndex((c) => c.type.name === 'Amp')
      const params = identifiers(ctx, amp < 0 ? argNodes : argNodes.slice(0, amp))
      const restParam =
        amp < 0 ? undefined : identifiers(ctx, argNodes.slice(amp + 1)).at(0)
      const [body] = exactly(ctx, 1, node, cs)
      return A.mkLam(params, body, range, restParam)
    }

    case 'If': {
      const [guard, ifB, elseB] = exactly(ctx, 3, node, cs)
      return A.mkIf(guard, ifB, elseB, range)
    }

    case 'And':
      return A.mkAnd(expsFromNodes(ctx, cs), range)

    case 'Or':
      return A.mkOr(expsFromNodes(ctx, cs), range)

    case 'Begin': {
      const exps = expsFromNodes(ctx, cs)
      return A.mkBegin(exps.length === 0 ? [missing(ctx, node)] : exps, range)
    }

    case 'AnonFn': {
      // #(body): the "#" marker, then the parenthesized body.
      // `%` identifiers inside are legal (anonFnDepth > 0), and a `#(...)` that
      // is itself nested inside one is rejected.
      if (ctx.anonFnDepth > 0) {
        ctx.report(node, 'Anonymous functions #(...) cannot be nested')
      }
      ctx.anonFnDepth++
      const [body] = exactly(ctx, 1, node, cs)
      ctx.anonFnDepth--
      return A.mkAnonFn(body, range)
    }

    case 'Application': {
      const exps = expsFromNodes(ctx, cs)
      if (exps.length === 0) {
        return A.mkLit(null, range)
      }
      return A.mkApp(exps[0], exps.slice(1), range)
    }

    case 'Let': {
      const bindingsNode = cs.find((c) => c.type.name === 'Bindings')
      const bindings = (bindingsNode === undefined ? [] : children(bindingsNode))
        .filter((c) => c.type.name === 'Binding')
        .map((c) => {
          const [pat, value] = patAndExp(ctx, c)
          return { pat, value }
        })
      const [body] = exactly(ctx, 1, node, cs)
      return A.mkLet(bindings, body, range)
    }

    case 'Cond': {
      const branches = cs
        .filter((c) => c.type.name === 'CondClause')
        .map((c) => {
          const [test, body] = exactly(ctx, 2, c, children(c))
          return { test, body }
        })
      // The grammar allows at most one, and only last.
      const elseClause = cs.find((c) => c.type.name === 'CondElseClause')
      const elseBody =
        elseClause === undefined
          ? undefined
          : exactly(ctx, 1, elseClause, children(elseClause))[0]
      return A.mkCond(branches, range, elseBody)
    }

    case 'Match': {
      const [scrutinee] = exactly(ctx, 1, node, cs)
      const branches = cs
        .filter((c) => c.type.name === 'MatchClause')
        .map((c) => {
          const [pat, body] = patAndExp(ctx, c)
          return { pat, body }
        })
      return A.mkMatch(scrutinee, branches, range)
    }

    default:
      throw new L.ICE(
        'lezer-bridge.expFromNode',
        `Unexpected expression node: ${node.type.name}`,
      )
  }
}

///// Statements ////////////////////////////////////////////////////////////////

/** A statement too malformed to keep, holding the expressions among `parts`. */
const unknownStmt = (ctx: Ctx, node: SyntaxNode, parts?: SyntaxNode[]): A.Stmt =>
  A.mkStmtExp(unknown(ctx, node, parts), ctx.range(node))

/**
 * Reads the name that a statement defines, if it has a usable one, and the
 * nodes that follow it.
 */
function definedName(
  ctx: Ctx,
  node: SyntaxNode,
): { name?: A.Identifier; rest: SyntaxNode[] } {
  const cs = children(node).filter((c) => !c.type.isError || isSkipped(ctx, c))
  const rest = cs.slice(cs.findIndex((c) => !c.type.isError) + 1)
  return rest.length > 0 && isIdentifier(rest[0])
    ? { name: identifier(ctx, rest[0]), rest: rest.slice(1) }
    : { rest }
}

function importFromNode(ctx: Ctx, node: SyntaxNode): A.Stmt {
  const range = ctx.range(node)
  // The keyword, the module, and optionally the qualified name (alias): a simple
  // identifier, so identifierName rejects a *qualified* alias.
  const [, target, aliasNode] = children(node).filter(
    (c) => !c.type.isError,
  ) as (SyntaxNode | undefined)[]
  // N.B., no parts: a module's name is not an expression.
  const malformed = unknownStmt(ctx, node, [])
  if (target === undefined) return malformed
  const alias =
    aliasNode && identifierName(ctx, aliasNode, 'Expected a module alias')
  if (aliasNode !== undefined && alias === undefined) return malformed
  if (target.type.name === 'String') {
    const filename = literal(ctx, target, A.mkLit)
    if (filename.tag === 'unknown') return malformed
    const written = filename.value as string
    const file = ctx.folder === undefined ? written : resolveName(ctx.folder, written)
    if (file === null) {
      ctx.report(
        target,
        `Cannot import ${MessageRenderer.render(written)}: it is outside of this file's folder`,
      )
      return malformed
    }
    return A.mkImport(file, 'file', range, alias)
  }
  const name = ctx.text(target)
  if (A.isQualifiedName(name)) {
    // A dotted, unquoted module name -- a builtin library name is always a
    // simple identifier, so this is almost certainly a file name missing
    // its quotes. Point the user at the fix rather than the generic
    // qualified-name-in-a-binder message.
    ctx.report(
      target,
      `Malformed import statement: a file name like "${name}" must be quoted, e.g. (import "${name}")`,
    )
    return malformed
  }
  const module = identifierName(ctx, target)
  return module === undefined
    ? malformed
    : A.mkImport(module, 'builtin', range, alias)
}

function stmtFromNode(ctx: Ctx, node: SyntaxNode): A.Stmt {
  const range = ctx.range(node)
  const cs = children(node)
  switch (node.type.name) {
    case 'Import':
      return importFromNode(ctx, node)

    case 'Define':
    case 'DefineExport': {
      const { name, rest } = definedName(ctx, node)
      if (name === undefined) return unknownStmt(ctx, node, rest)
      const [value] = exactly(ctx, 1, node, rest)
      const mk = node.type.name === 'Define' ? A.mkDefine : A.mkDefineExport
      return mk(name, value, range, precedingComments(ctx, node))
    }

    // Each name is a reference to a top-level binding -- a simple identifier
    // (identifier rejects a qualified name), never a binder.
    case 'Export':
      return A.mkExport(identifiers(ctx, cs), range)

    case 'Display':
      return A.mkDisp(exactly(ctx, 1, node, cs)[0], range)

    case 'Struct': {
      const { name, rest } = definedName(ctx, node)
      if (name === undefined) return unknownStmt(ctx, node, rest)
      const fieldList = rest.find((c) => c.type.name === 'FieldList')
      const fields = fieldList === undefined ? [] : children(fieldList)
      return A.mkStruct(name, identifiers(ctx, fields), range)
    }

    case 'SExpr':
      return A.mkStmtExp(exactly(ctx, 1, node, cs)[0], range)

    default:
      throw new L.ICE(
        'lezer-bridge.stmtFromNode',
        `Unexpected statement node: ${node.type.name}`,
      )
  }
}

///// Entry point ///////////////////////////////////////////////////////////////

/** Knobs for {@link parseProgramFromSource}. */
export interface ParseOptions {
  /**
   * The folder that this file is in, where the files are that it imports. Each
   * import then has the file's full name, so that a file has one name wherever it
   * is imported (#570). Omitted, it has the name as it is written, which is what
   * the formatter needs.
   */
  folder?: string
  /**
   * Whether internal `##...##` names may be written at all -- bound or
   * referenced. Set only for src/lib/runtime.scm, the interop layer that
   * defines the primitives expansion injects; every other program is denied
   * the shape. N.B., this does not reach the docstring sub-parsers
   * (src/scheme/docstring/), which re-parse a predicate or an `@example` with
   * default options -- so a runtime.scm docstring naming an internal in either
   * is dropped. See the note at the top of that file.
   */
  allowInternalNames?: boolean
}

/** @returns whether any part of `tree` did not parse. */
function hasSyntaxError(tree: Tree): boolean {
  let found = false
  tree.iterate({
    enter: (node) => {
      found ||= node.type.isError
      return !found
    },
  })
  return found
}

/** Orders diagnostics by where they start in the source. */
const byPosition = (a: ScamperDiagnostic, b: ScamperDiagnostic): number =>
  (a.range?.begin.idx ?? 0) - (b.range?.begin.idx ?? 0)

/** Reads the statements of `tree`, which is what the text `parsed` parses to. */
function progFromTree(ctx: Ctx, tree: Tree, { repairs, forms }: Stretch): A.Prog {
  const reported = ctx.diagnostics.length
  for (const { message, from, to } of repairs) {
    ctx.diagnostics.push(
      mkDiagnostic('Parse', 'error', message, ctx.rangeOf(from, to - 1)),
    )
  }
  /**
   * Whether `node` is a leftover of the form before it. Where a form has
   * something it should not, such as a second body, Lezer ends it there and
   * reads the rest as statements, though it is still inside the brackets. What
   * begins a line really is a statement, after a form that was never closed.
   */
  const isLeftover = (node: SyntaxNode): boolean => {
    const { idx, col } = ctx.range(node).begin
    return (
      (node.type.isError || col > 1) &&
      forms.some((f) => f.from < idx && idx < f.to)
    )
  }
  const prog: A.Prog = []
  for (const node of children(tree.topNode)) {
    const leftover = isLeftover(node)
    // Why there is anything left over has usually been reported already.
    if (!node.type.isError || !leftover || ctx.diagnostics.length === reported) {
      reportSyntaxErrors(ctx, node)
    }
    if (leftover) {
      if (!node.type.isError) prog.push(unknownStmt(ctx, node))
    } else if (node.type.isError) {
      // N.B., a stray error node here (e.g. a lone quote mark) isn't part of any
      // statement at all, so it is one of its own.
      prog.push(unknownStmt(ctx, node))
    } else {
      prog.push(stmtFromNode(ctx, node))
    }
  }
  return prog
}

/**
 * Reports each import in `prog` that comes after another statement. A file's
 * imports load before it runs, so they belong at its top (R7RS 5.1).
 */
function reportLateImports(diagnostics: ScamperDiagnostic[], prog: A.Prog): void {
  // N.B., what does not parse might be an import that is still being typed.
  const body = prog.findIndex((s) =>
    s.tag !== 'import' && !(s.tag === 'stmtexp' && s.expr.tag === 'unknown'))
  if (body < 0) return
  for (const stmt of prog.slice(body)) {
    if (stmt.tag === 'import') {
      // N.B., not a 'Parse' error, which would mean that what it brings is
      // unknown, and silence every warning about an undefined name.
      diagnostics.push(mkDiagnostic('Scope', 'error',
        'Imports must come before everything else in a file', stmt.range))
    }
  }
}

/**
 * Parses `src` as far as it can be, whatever is wrong with it. A program that
 * does not parse has its brackets repaired first (see repair.ts).
 * @param diagnostics gains an error for everything wrong, and is untouched
 *        only if the program is one that can run
 */
export function parseProgramFromSource(
  diagnostics: ScamperDiagnostic[],
  src: string,
  opts: ParseOptions = {},
): A.Prog {
  const lineStarts = computeLineStarts(src)
  const found: ScamperDiagnostic[] = []
  const read = (stretch: Stretch, tree: Tree) =>
    progFromTree(
      new Ctx(src, lineStarts, stretch, found, opts.allowInternalNames, opts.folder),
      tree,
      stretch,
    )
  const tree = parser.parse(src)
  const prog = hasSyntaxError(tree)
    ? repairBrackets(src).flatMap((s) => read(s, parser.parse(s.text)))
    : read({ text: src, toSource: (i) => i, repairs: [], forms: [], unclosed: [] }, tree)
  reportLateImports(found, prog)
  diagnostics.push(...found.sort(byPosition))
  return prog
}
