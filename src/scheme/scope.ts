import * as L from '../lpm'
import { ICE } from '../lpm'
import { notDefinedMsg } from '../lpm/not-defined.js'
import { ScamperDiagnostic, isPlaceable, mkDiagnostic } from './diagnostic.js'
import * as A from './ast.js'
import { astChildNodes } from './comments.js'
import {
  ComplexPred,
  FunctionDoc,
  Pred,
  parseFunctionDocFromComments,
} from './docstring/docstring'
import { Struct, libraryStructs } from '../lib/structs.js'
import * as SymbolDB from './symbol-db.js'
import {
  ShapeEnv,
  documentedLambda,
  shapeEnvFor,
  shapeOf,
} from './function-shape.js'

/**
 * Reports a "duplicate variable" diagnostic for each name that appears more
 * than once in a binding list (lambda parameters, let bindings).
 * @param range the source range to attach to any diagnostic
 */
function checkDuplicateVars(
  diagnostics: ScamperDiagnostic[],
  vars: string[],
  range: L.Range,
) {
  const seen = new Set<string>()
  for (const v of vars) {
    if (seen.has(v)) {
      diagnostics.push(
        mkDiagnostic(
          'Scope',
          'warning',
          `Duplicate variable '${v}' encountered in binding list`,
          range,
        ),
      )
    }
    seen.add(v)
  }
}

/**
 * Scope-checks a match pattern, adding its binders to `locals` and reporting
 * any variable bound more than once within the pattern.
 */
function scopeCheckPat(
  diagnostics: ScamperDiagnostic[],
  locals: Set<string>,
  p: A.Pat,
) {
  switch (p.tag) {
    case 'id': {
      if (locals.has(p.name)) {
        diagnostics.push(
          mkDiagnostic(
            'Scope',
            'warning',
            `Duplicate binding variable '${p.name}' encountered in pattern`,
            p.range,
          ),
        )
      } else {
        locals.add(p.name)
      }
      return
    }

    case 'pwild':
    case 'plit':
    case 'unknown':
      return

    case 'pctor':
    case 'pvec': {
      p.args.forEach((p) => {
        scopeCheckPat(diagnostics, locals, p)
      })
      return
    }
  }
}

/**
 * Warns of each pattern (name p1 ... pk) in `node` that can never match (#870),
 * because no struct has that name, or none of that name has k fields.
 * @param structs those of the libraries, the program and the files it imports
 * @param mentioned the names that what does not parse may define
 */
function checkPatternNames(
  diagnostics: ScamperDiagnostic[],
  structs: Struct[],
  mentioned: Names,
  node: A.SchemeNode,
): void {
  if (node.tag === 'pctor' && !mentioned.includes(node.name.name)) {
    const { name, range } = node.name
    const warn = (why: string) => {
      diagnostics.push(
        mkDiagnostic('Scope', 'warning', `${why}, so this pattern never matches`, range),
      )
    }
    const counts = new Set(structs.filter((s) => s.name === name).map((s) => s.fields))
    if (counts.size === 0) {
      warn(`No struct is named '${name}'`)
    } else if (!counts.has('any') && !counts.has(node.args.length)) {
      const fields = [...counts].sort().join(' or ')
      warn(`Struct '${name}' has ${fields} ${fields === '1' ? 'field' : 'fields'}`)
    }
  }
  astChildNodes(node).forEach((child) => {
    checkPatternNames(diagnostics, structs, mentioned, child)
  })
}

/**
 * A qualified-import table: each imported module's alias (the qualified name it
 * was given, e.g. `img` from `(import image img)`) mapped to the source module
 * it names and the set of binding names it exports. Aliases live in their own
 * namespace, distinct from value bindings -- `img` names the module for
 * `img.member` references and never collides with a `(define img ...)`.
 */
type QualifiedModules = Map<string, { source: SymbolDB.Source; exports: Set<string> }>

/** @returns the names, such as `img.circle`, that a program with `modules` has `name` under */
const qualifiedNamesOf = (name: string, modules: QualifiedModules): string[] =>
  [...modules].filter(([, { exports }]) => exports.has(name)).map(([alias]) => `${alias}.${name}`)

/** The names that are, or for all that can be told may be, bound at top level. */
interface Names {
  includes: (name: string) => boolean
}

/**
 * Scope-checks an expression, reporting references to names bound in neither
 * `locals` (lexical scope) nor `globals` (top level), plus duplicate binders. A
 * qualified reference (`mod.member`) is resolved against `qualified` instead.
 */
function scopeCheckExp(
  diagnostics: ScamperDiagnostic[],
  globals: Names,
  qualified: QualifiedModules,
  locals: string[],
  e: A.Exp,
) {
  switch (e.tag) {
    case 'id': {
      if (locals.includes(e.name) || globals.includes(e.name)) {
        return
      }
      if (A.isQualifiedName(e.name)) {
        // A qualified reference resolves only through its module's alias -- never
        // against locals/globals (a binder can never be qualified).
        const { qualifier, member } = A.splitQualifiedName(e.name)
        const mod = qualified.get(qualifier)
        if (mod === undefined) {
          diagnostics.push(
            mkDiagnostic(
              'Scope',
              'warning',
              `No imported module is qualified as '${qualifier}'`,
              e.range,
            ),
          )
        } else if (!mod.exports.has(member)) {
          diagnostics.push(
            mkDiagnostic(
              'Scope',
              'warning',
              `Module '${qualifier}' (${mod.source.module}) has no exported binding '${member}'`,
              e.range,
            ),
          )
        }
        return
      }
      diagnostics.push(
        mkDiagnostic(
          'Scope',
          'warning',
          notDefinedMsg(e.name, qualifiedNamesOf(e.name, qualified)),
          e.range,
        ),
      )
      return
    }

    // Neither a literal nor a hole references a name or binds one, and any name
    // in what does not parse may be bound (see mentionedNames).
    case 'lit':
    case 'hole':
    case 'unknown':
      return

    case 'app': {
      scopeCheckExp(diagnostics, globals, qualified, locals, e.head)
      e.args.forEach((e) => {
        scopeCheckExp(diagnostics, globals, qualified, locals, e)
      })
      return
    }

    case 'lam': {
      // N.B., do we want to warn in the case of shadowed variables?
      const allParams = (
        e.restParam ? [...e.params, e.restParam] : e.params
      ).map((p) => p.name)
      checkDuplicateVars(diagnostics, allParams, e.range)
      scopeCheckExp(diagnostics, globals, qualified, [...locals, ...allParams], e.body)
      return
    }
    case 'let': {
      // letrec: every binder is in scope throughout -- across all binding
      // values and the body. A forward reference to a not-yet-evaluated binding
      // is an eager-evaluation *runtime* error, not a scope error, so it is not
      // flagged here. A name bound by more than one binding has no single
      // letrec slot, so it is a hard error.
      const bindingVars = new Set<string>()
      e.bindings.forEach((b) => {
        const patVars = new Set<string>()
        scopeCheckPat(diagnostics, patVars, b.pat)
        for (const v of patVars) {
          if (bindingVars.has(v)) {
            diagnostics.push(
              mkDiagnostic('Scope', 'error', `Duplicate binding '${v}' in let`, e.range),
            )
          }
          bindingVars.add(v)
        }
      })
      const scope = [...locals, ...bindingVars]
      e.bindings.forEach((b) => {
        scopeCheckExp(diagnostics, globals, qualified, scope, b.value)
      })
      scopeCheckExp(diagnostics, globals, qualified, scope, e.body)
      return
    }
    case 'if': {
      scopeCheckExp(diagnostics, globals, qualified, locals, e.guard)
      scopeCheckExp(diagnostics, globals, qualified, locals, e.ifB)
      scopeCheckExp(diagnostics, globals, qualified, locals, e.elseB)
      return
    }
    case 'match': {
      scopeCheckExp(diagnostics, globals, qualified, locals, e.scrutinee)
      e.branches.forEach((b) => {
        const bindingVars = new Set<string>()
        scopeCheckPat(diagnostics, bindingVars, b.pat)
        scopeCheckExp(diagnostics, globals, qualified, [...locals, ...bindingVars], b.body)
      })
      return
    }
    default:
      throw new ICE('scopeCheckExp', `Non-core expression encountered ${e.tag}`)
  }
}

// TODO: test this
/**
 * Scope-checks a docstring predicate, reporting a "Docstring" warning if it
 * names a global that is not defined.
 */
function scopeCheckPred(
  diagnostics: ScamperDiagnostic[],
  predicate: Pred,
  globals: Names,
) {
  if (A.isVar(predicate)) {
    if (!globals.includes(predicate.name)) {
      diagnostics.push(
        mkDiagnostic('Docstring', 'warning', `Undefined predicate "${predicate.name}"`,
          predicate.range,
        ),
      )
    }
  } else {
    scopeCheckComplexPred(diagnostics, predicate, globals)
  }
}

// TODO: test this
/** Scope-checks an applied docstring predicate and each of its arguments. */
function scopeCheckComplexPred(
  diagnostics: ScamperDiagnostic[],
  { head: { name }, args, range }: ComplexPred,
  globals: Names,
) {
  if (!globals.includes(name)) {
    diagnostics.push(
      mkDiagnostic('Docstring', 'warning', `Undefined predicate "${name}"`, range),
    )
  }
  for (const arg of args) {
    scopeCheckPred(diagnostics, arg, globals)
  }
}

// example function doc + function definition combo
// ;;; (append lst val) -> list?
// ;;;   lst : list?
// ;;;     The list to append to.
// ;;;   val : any
// ;;; Appends val to lst and returns the resulting list.
// ;;; @example (append (list 1 2 3) 4) -> (list 1 2 3 4)
// ;;; @tag list ...
// (define append
//   (lambda (lst val) ...))
// TODO: test this
/**
 * Scope-checks a definition's already-parsed docstring against the value it
 * documents, reporting mismatches (wrong parameter names, undefined predicates,
 * missing descriptions) as "Docstring" warnings. A docstring in the constant
 * form -- `name: predicate` (#412) -- describes no parameters, so only its name
 * and its predicate are checked.
 *
 * N.B., takes the already-parsed `doc` rather than reading it off the Define,
 * since docstring parsing can fail and that failure is handled by the caller;
 * everything reported here is a *semantic* mismatch between a valid docstring
 * and its function, not a real scope error.
 */
function scopeCheckFunctionDoc(
  diagnostics: ScamperDiagnostic[],
  doc: FunctionDoc,
  { name: nameId, value }: A.Define,
  globals: Names,
  shapes: ShapeEnv,
): void {
  const name = nameId.name
  const {
    signature: {
      function: {
        head: { name: docName },
        args,
      },
      predicate,
      range: sigRange,
      isConstant,
    },
    params: docParamDescriptions,
    // TODO: we don't scope check tags for now
    // tags,
    range: docRange,
  } = doc

  // (append...
  // N.B., the name is checked before anything else because both forms name one.
  if (name !== docName) {
    diagnostics.push(
      mkDiagnostic('Docstring', 'warning', `Docstring name "${docName}" does not match defined name "${name}"`,
        sigRange,
      ),
    )
    // this is not a catastrophic error, continue parsing
  }

  // #450: a constant is documented `name: predicate` (#412) and names no
  // parameters, so its predicate is the whole of what is left to check. Its
  // value is whatever the definition binds, lambda or not.
  if (isConstant) {
    scopeCheckPred(diagnostics, predicate, globals)
    return
  }

  // #745: a function is not only a bare lambda. This used to be
  // `!A.isLam(value)`, which reported `(let (...) (lambda ...))`, `(o f g)`,
  // `(if c f g)` and `(define inc add1)` as mistakes. Only a value positively
  // known not to be a function is one; see function-shape.ts.
  if (shapeOf(value, shapes) === 'not-function') {
    diagnostics.push(
      mkDiagnostic('Docstring', 'warning', 'Function docstring attached to non-function definition. A constant is documented "name: predicate".',
        doc.range,
      ),
    )
    return
  }

  // The lambda the docstring's parameters describe, where one can be found
  // through the forms that merely choose between values. When none can -- the
  // function came out of `(o f g)`, say -- the parameters cannot be checked
  // against anything, but the predicates still can, and before #745 the early
  // return above skipped those too.
  const lam = documentedLambda(value)
  if (lam === undefined) {
    scopeCheckPred(diagnostics, predicate, globals)
    for (const p of docParamDescriptions) {
      scopeCheckPred(diagnostics, p.predicate, globals)
    }
    return
  }

  const paramNames = lam.params.map((p) => p.name)
  const docParams = [...args.map((v) => v.name)]

  // ... lst val)...
  for (const param of paramNames) {
    const nextDocParam = docParams.shift()
    if (nextDocParam === undefined) {
      diagnostics.push(
        mkDiagnostic('Docstring', 'warning', `Expected function parameter "${param}" to be defined in docstring signature`,
          sigRange,
        ),
      )
      continue
    }
    if (param !== nextDocParam) {
      diagnostics.push(
        mkDiagnostic('Docstring', 'warning', `Function signature defines parameter "${param}" in this position but docstring signature instead defines "${nextDocParam}"`,
          sigRange,
        ),
      )
    }
  }
  // don't check for remaining parameters, docstring param description check will get that

  // ... -> list?...
  scopeCheckPred(diagnostics, predicate, globals)

  // ...lst : list?... (param descriptions)
  const paramWasChecked = new Map<string, boolean>(
    [...paramNames].map((p) => [p, false]),
  )
  for (const {
    name: pName,
    predicate: pPred,
    range: pRange,
  } of docParamDescriptions) {
    if (!paramNames.includes(pName)) {
      diagnostics.push(
        mkDiagnostic('Docstring', 'warning', `Docstring describes unknown function parameter "${pName}"`,
          pRange,
        ),
      )
    }
    paramWasChecked.set(pName, true)
    scopeCheckPred(diagnostics, pPred, globals)
  }
  for (const [pName, wasChecked] of paramWasChecked) {
    if (wasChecked) {
      continue
    }
    diagnostics.push(
      mkDiagnostic('Docstring', 'warning', `Description of function parameter "${pName}" missing`,
        docRange,
      ),
    )
  }
  // TODO: validate @example calls the documented function with the correct arity
  // TODO: validate @example results satisfy the signature return predicate
  return
}

/**
 * Resolves an import to the identifiers it exports, reporting a diagnostic (and
 * returning undefined) if the module is an unknown built-in or a missing file.
 */
async function resolveImport(
  diagnostics: ScamperDiagnostic[],
  s: A.Import,
): Promise<SymbolDB.Export[] | undefined> {
  if (s.kind === 'builtin') {
    const mod = SymbolDB.get(s)
    if (mod === undefined) {
      diagnostics.push(
        mkDiagnostic(
          'Scope',
          'warning',
          `No such built-in library: '${s.module}'`,
          s.range,
        ),
      )
    }
    return mod
  }

  // File import. N.B., import '../fs' lazily -- a static import would pull the
  // OPFS implementation into this module's (widely-imported) graph and disturb
  // tests that mock the file system (see symbol-db.ts).
  const { getFS } = await import('../fs')
  let exists: boolean
  try {
    exists = await getFS().fileExists(s.module)
  } catch (e) {
    // The host may not be able to say, such as a server that cannot be reached.
    // Report its complaint as a diagnostic rather than letting it abort the
    // whole check.
    diagnostics.push(
      mkDiagnostic(
        'Scope',
        'warning',
        e instanceof Error ? e.message : String(e),
        s.range,
      ),
    )
    return undefined
  }
  if (!exists) {
    diagnostics.push(
      mkDiagnostic('Scope', 'warning', `File '${s.module}' does not exist`, s.range),
    )
    return undefined
  }
  // Imported files' symbols were loaded into the DB before scope checking (see
  // SymbolDB.loadTransitiveImports). One that is broken is reported, but
  // still offers the names that could be read.
  const mod = SymbolDB.get(s)
  if (mod === undefined || SymbolDB.isBroken(s.module)) {
    diagnostics.push(
      brokenImport(`'${s.module}'`, SymbolDB.syntaxErrorIn(s.module), s.range),
    )
  }
  return mod
}

/**
 * @param file the name of a file that cannot be loaded, in quotes
 * @param syntaxError the first thing in it that does not parse, if that is why.
 *        Then the program cannot run, and nothing else would say where to look.
 * @param range the import that needs it
 */
function brokenImport(
  file: string,
  syntaxError: ScamperDiagnostic | undefined,
  range: L.Range,
): ScamperDiagnostic {
  if (syntaxError === undefined) {
    return mkDiagnostic('Scope', 'warning', `Could not load module ${file}`, range)
  }
  const line = syntaxError.range === undefined
    ? '' : ` on line ${syntaxError.range.begin.line.toString()}`
  return mkDiagnostic(
    'Scope', 'error', `The file ${file} has an error${line}: ${syntaxError.message}`, range)
}

/**
 * What introduced a top-level name: `null` for a define, else the module that
 * an imported name is from, however many files passed it on. The `kind` is part of the identity, not decoration: a builtin
 * library and a file can carry the same name (a file called `image` beside the
 * `image` library), and they are two different modules.
 */
type ImportSource = SymbolDB.Source | null

/** @returns whether `prev` is the very module `s`, re-imported */
function isSameModule(prev: ImportSource, s: SymbolDB.Source): boolean {
  return prev?.module === s.module && prev.kind === s.kind
}

/**
 * @returns whether the name `prev` introduced and the one `s` imports are one
 *   binding rather than two: both come from a builtin library, and both
 *   libraries export `name` as the same value (#682). A define (`null`) and
 *   what a file defines are always a second binding -- a file may even be named
 *   after a library, and is still not that library.
 */
function sharesBinding(
  prev: ImportSource,
  s: SymbolDB.Source,
  name: string,
): boolean {
  return (
    prev?.kind === 'builtin' &&
    s.kind === 'builtin' &&
    SymbolDB.exportSameBinding(prev.module, s.module, name)
  )
}

/**
 * First pass over the top level: records every binding a statement introduces
 * (a define's name, or an import's exported names) into `globals`, so that all
 * top-level definitions are mutually visible regardless of their order in the
 * program. This matches Racket module semantics -- every module-level
 * definition and import shares one mutually-recursive scope covering the whole
 * body -- so top-level mutual recursion and forward references resolve.
 *
 * It also resolves imports (reporting a missing / unparseable / unknown module)
 * and flags name collisions. A collision between two *user-introduced* names --
 * define/define, define/import, or import/import -- is reported symmetrically,
 * regardless of order (Racket: "an identifier can be either imported or defined
 * ... but not both"). `sources` maps each user-introduced name to the module
 * that it is from (`null` for a define), so re-importing the same module is
 * idempotent and a library import that merely re-binds a standard-library name
 * is not spuriously flagged. Two *different* libraries exporting one name are
 * likewise not flagged when both export the same value
 * (SymbolDB.exportSameBinding): several of them re-export one shared native,
 * and whichever binding wins guards it (#682).
 */
async function collectTopLevelBindings(
  diagnostics: ScamperDiagnostic[],
  globals: string[],
  qualified: QualifiedModules,
  sources: Map<string, ImportSource>,
  s: A.Stmt,
): Promise<void> {
  switch (s.tag) {
    case 'import': {
      const ids = await resolveImport(diagnostics, s)
      if (ids === undefined) {
        return
      }
      if (s.alias !== undefined) {
        // Qualified import: the module's names are reachable only as
        // `alias.member`, never injected unqualified into `globals`. Register
        // the alias -> exports mapping (in its own namespace, so it never
        // collides with a define/value name). Re-importing the same module
        // under the same alias is idempotent; a different module under an
        // in-use alias is a collision.
        const prev = qualified.get(s.alias)
        if (prev !== undefined && !isSameModule(prev.source, s)) {
          diagnostics.push(
            mkDiagnostic(
              'Scope',
              'warning',
              `Qualified name '${s.alias}' is already bound to module '${prev.source.module}'`,
              s.range,
            ),
          )
        } else if (prev === undefined) {
          qualified.set(s.alias, {
            source: s,
            exports: new Set(ids.map((id) => id.name)),
          })
        }
        return
      }
      for (const { name, from = s } of ids) {
        const prev = sources.get(name)
        if (prev === undefined) {
          if (!globals.includes(name)) {
            globals.push(name)
          }
          sources.set(name, from)
        } else if (!isSameModule(prev, from)) {
          // Introduced by a define (null) or by another module -- a
          // collision, unless both are builtin libraries exporting the name as
          // the same value. Several of them re-export one shared native
          // (#682); the wrappers still shadow each other, but they are built
          // from the same signature, so which one wins cannot be observed.
          if (!sharesBinding(prev, from, name)) {
            diagnostics.push(
              mkDiagnostic(
                'Scope',
                'warning',
                `Global variable '${name}' is already defined`,
                s.range,
              ),
            )
          }
        }
        // Otherwise the same module's name again, whether that module is
        // re-imported or a file passes the name on: idempotent, skip.
      }
      return
    }

    case 'define': {
      const name = s.name.name
      if (globals.includes(name)) {
        diagnostics.push(
          mkDiagnostic(
            'Scope',
            'warning',
            `Global variable '${name}' is already defined`,
            s.range,
          ),
        )
      } else {
        globals.push(name)
      }
      // Mark as user-introduced so a later import of the same name collides.
      sources.set(name, null)
      return
    }

    case 'export':
    case 'display':
    case 'stmtexp':
      // Introduces no top-level binding. (An export's names are validated in
      // the second pass, once every top-level binding has been collected.)
      return

    default:
      throw new ICE(
        'collectTopLevelBindings',
        `Non-core statement encountered ${s.tag}`,
      )
  }
}

/** @returns whether any of the syntax errors in `diagnostics` is within `s` */
function hasSyntaxError(diagnostics: ScamperDiagnostic[], s: A.Stmt): boolean {
  const { begin, end } = s.range
  return diagnostics.some(
    (d) =>
      d.phase === 'Parse' &&
      isPlaceable(d) &&
      begin.idx <= d.range.begin.idx &&
      d.range.begin.idx <= end.idx,
  )
}

/** @returns everything within `node` that does not parse */
function unknownsIn(node: A.SchemeNode): A.Unknown[] {
  return node.tag === 'unknown' ? [node] : astChildNodes(node).flatMap(unknownsIn)
}

/** @returns whether `s` is an import that does not parse */
function isBrokenImport(diagnostics: ScamperDiagnostic[], s: A.Stmt): boolean {
  if (s.tag === 'import') return hasSyntaxError(diagnostics, s)
  return (
    s.tag === 'stmtexp' &&
    s.expr.tag === 'unknown' &&
    /^\(\s*import\b/.test(s.expr.text)
  )
}

/**
 * @returns the names that what does not parse in `prog` may bind or refer to,
 *   so that a mistake in a definition does not make every use of it one too:
 *   any name spelled or defined there, any accessor of a struct, and any name at
 *   all if it is an import
 */
function mentionedNames(
  diagnostics: ScamperDiagnostic[],
  prog: A.Prog,
  qualified: QualifiedModules,
): Names {
  if (prog.some((s) => isBrokenImport(diagnostics, s))) {
    return { includes: () => true }
  }
  const broken = prog.flatMap((s) =>
    s.tag === 'define' && hasSyntaxError(diagnostics, s) ? [s.name.name] : [],
  )
  // Half a struct lacks fields, and with them accessors such as `point-x`.
  const prefixes = broken.map((name) => `${name}-`)
  const texts = prog.flatMap(unknownsIn).map((u) => u.text)
  const spelled = new Set([
    ...broken,
    ...texts.flatMap((text) => text.split(/[\s()[\]{}"';]+/)),
    // `img.`, half of a qualified name, is read as a reference to `img`.
    ...(texts.length > 0 ? qualified.keys() : []),
  ])
  return {
    includes: (name) =>
      spelled.has(name) || prefixes.some((prefix) => name.startsWith(prefix)),
  }
}

/**
 * Second pass over the top level: scope-checks each statement's bodies (and a
 * define's docstring) against the fully-populated `globals`.
 */
function scopeCheckStmtBodies(
  diagnostics: ScamperDiagnostic[],
  globals: Names,
  qualified: QualifiedModules,
  shapes: ShapeEnv,
  s: A.Stmt,
): void {
  switch (s.tag) {
    case 'import':
      return

    case 'export': {
      for (const { name, range } of s.names) {
        if (!globals.includes(name)) {
          diagnostics.push(
            mkDiagnostic('Scope', 'warning', `Exporting undefined variable '${name}'`, range),
          )
        }
      }
      return
    }

    case 'define': {
      scopeCheckExp(diagnostics, globals, qualified, [], s.value)
      if (s.docComments) {
        // A malformed docstring is collected as a "Docstring" warning, the
        // same treatment as a semantic mismatch -- not a real scope error.
        const { doc, diagnostics: docDiagnostics } =
          parseFunctionDocFromComments(s.docComments)
        diagnostics.push(...docDiagnostics)
        // Half a definition cannot be held to its docstring.
        if (doc && !hasSyntaxError(diagnostics, s)) {
          scopeCheckFunctionDoc(diagnostics, doc, s, globals, shapes)
        }
      }
      return
    }

    case 'display':
      scopeCheckExp(diagnostics, globals, qualified, [], s.value)
      return

    case 'stmtexp':
      scopeCheckExp(diagnostics, globals, qualified, [], s.expr)
      return

    default:
      throw new ICE(
        'scopeCheckStmtBodies',
        `Non-core statement encountered ${s.tag}`,
      )
  }
}

/**
 * Scope-checks an (expanded) program, collecting diagnostics. Loads every
 * transitively-imported file's symbols first, seeds the runtime and prelude
 * globals, then checks it in two passes so top-level definitions are mutually
 * recursive: collect all top-level bindings, then check every statement's body.
 * @param diagnostics the syntax errors in `prog`, which has an Unknown for what
 *        does not parse; gains whatever else is found
 */
export async function scopeCheckProgram(
  diagnostics: ScamperDiagnostic[],
  prog: A.Prog,
) {
  // Ensure every imported file's symbols are in the DB before we resolve names.
  // Failures found below the top level are reported here (a direct import's
  // failure is reported when it is resolved in collectTopLevelBindings).
  const { failures, structs: ownStructs } = await SymbolDB.loadTransitiveImports(prog)
  for (const f of failures) {
    const file = `'${f.filename}' (imported by '${f.importer}')`
    diagnostics.push(brokenImport(file, f.syntaxError, f.range))
  }
  const globals = SymbolDB.alwaysImported.flatMap((s) =>
    (SymbolDB.get(s) ?? []).map((id) => id.name))
  // Two passes so that top-level definitions are mutually recursive: collect
  // every top-level binding first (also resolving imports, registering qualified
  // module aliases, and flagging name collisions), then check each statement's
  // bodies against the full set.
  const sources = new Map<string, ImportSource>()
  const qualified: QualifiedModules = new Map()
  for (const s of prog) {
    await collectTopLevelBindings(diagnostics, globals, qualified, sources, s)
  }
  // Built once for the whole program: it reads every library name's value and
  // classifies each top-level definition, which the per-statement pass below
  // then only consults (#745).
  const shapes = shapeEnvFor(prog)
  const mentioned = mentionedNames(diagnostics, prog, qualified)
  const names: Names = {
    includes: (name) => globals.includes(name) || mentioned.includes(name),
  }
  const structs = [...libraryStructs, ...ownStructs]
  for (const s of prog) {
    scopeCheckStmtBodies(diagnostics, names, qualified, shapes, s)
    // Half a pattern cannot be held to a struct.
    if (!hasSyntaxError(diagnostics, s)) {
      checkPatternNames(diagnostics, structs, mentioned, s)
    }
  }
}
