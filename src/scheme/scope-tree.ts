import * as A from './ast.js'
import { Range, rangeContainsRange, rangeUnion } from '../lpm/range.js'
import * as SymbolDB from './symbol-db.js'

/** A collection of symbol tables, organized by nested scopes. */
export class ScopeTree {
  /**
   * The range of this scope. Must be contained within the range of the parent scope (if any)
   * and its children must be entirely contained within this range.
   */
  private range: Range
  /** The parent scope or undefined if this is the top-level (global) scope */
  private parent: ScopeTree | undefined
  /** The identifiers bound by this current scope */
  private identifiers: SymbolDB.Export[]
  /** The children scopes, ordered by (non-overlapping) ranges */
  private children: ScopeTree[]

  /**
   * Constructs a new scope tree. Note that the parent link of this scope is set
   * when it this scope tree is made the child of another.
   * @param identifiers the identifiers contained in this scope (but not subscopes)
   * @param children the child scopes of this scope, ordered by (non-overlapping) ranges
   */
  constructor (range: Range, identifiers: SymbolDB.Export[], children: ScopeTree[]) {
    this.range = range
    this.parent = undefined
    this.children = children
    this.identifiers = identifiers

    // N.B., ensure that parent (back links) are set
    for (const child of this.children) {
      child.parent = this
    }
  }

  /**
   * @return the innermost scope that is wholly encompassed by the given range or
   *         undefined if no such scope exists. 
   */
  public getInnermostScope (range: Range): ScopeTree | undefined {
    // If range is not contained within this scope, then bail
    if (!rangeContainsRange(this.range, range)) {
      return undefined
    } else {
      // If it is, try to find a child scope that contains this range
      for (const child of this.children) {
        const innermost = child.getInnermostScope(range)
        if (innermost !== undefined) {
          return innermost
        }
      }
    }
    // Otherwise, this is the innermost scope that contains the range
    return this
  }

  /**
   * @return all the identifiers visible in this scope in order of local-to-global scope.
   */
  public getVisibleIdentifiers (): SymbolDB.Export[] {
    return [...this.identifiers, ...this.parent?.getVisibleIdentifiers() ?? []]
  }
}

/***** Scope tree creation from ASTs ******************************************/

/**
 * @returns the pattern variables (binders) introduced by the pattern
 */
function patternIdentifiers(pat: A.Pat): A.Identifier[] {
  switch (pat.tag) {
    case 'id':
      return [pat]
    // N.B., a constructor's head is a reference, not a binder -- only its
    // arguments contribute pattern variables.
    case 'pctor':
    case 'pvec':
      return pat.args.flatMap(patternIdentifiers)
    case 'pwild':
    case 'plit':
    case 'unknown':
      return []
  }
}

/**
 * @returns the child scopes introduced within the expression, in source order, for the enclosing scope
 */
function scopesInExp(exp: A.Exp): ScopeTree[] {
  // N.B., binding forms build a ScopeTree; every other form is transparent and
  // just forwards its sub-expressions' scopes. Sub-expressions are visited
  // left-to-right (source order), so the result is already ordered by
  // non-overlapping range as ScopeTree requires.
  switch (exp.tag) {
    // Leaves: no sub-expressions, no scopes.
    case 'id':
    case 'lit':
    case 'hole':
      return []

    // Transparent forms: forward the scopes of every sub-expression.
    case 'app':
      return [exp.head, ...exp.args].flatMap(scopesInExp)
    case 'vec':
      return exp.exps.flatMap(scopesInExp)
    case 'unknown':
      return exp.parts.flatMap(scopesInExp)
    case 'obj':
      return exp.pairs.flatMap((p) => [
        ...scopesInExp(p.key),
        ...scopesInExp(p.value),
      ])
    case 'if':
      return [exp.guard, exp.ifB, exp.elseB].flatMap(scopesInExp)
    case 'begin':
    case 'and':
    case 'or':
      return exp.exps.flatMap(scopesInExp)
    // #(...) binds its `%` parameters implicitly (they have no binder nodes to
    // surface here), so it is treated as transparent: forward its body's scopes
    // and leave the `%` references to resolve elsewhere.
    case 'anonfn':
      return scopesInExp(exp.body)
    case 'cond':
      return [
        ...exp.branches.flatMap((b) => [
          ...scopesInExp(b.test),
          ...scopesInExp(b.body),
        ]),
        ...(exp.elseBody === undefined ? [] : scopesInExp(exp.elseBody)),
      ]

    // Binding forms.
    case 'lam': {
      // Parameters (and the rest parameter, if any) are visible throughout the
      // whole lambda form.
      const bound = exp.restParam
        ? [...exp.params, exp.restParam]
        : exp.params
      return [new ScopeTree(exp.range, bound, scopesInExp(exp.body))]
    }
    case 'let': {
      // letrec: every binder is in scope across all binding values and the
      // body, so the whole let is one scope with those as children.
      const binders = exp.bindings.flatMap((b) => patternIdentifiers(b.pat))
      const children = [
        ...exp.bindings.flatMap((b) => scopesInExp(b.value)),
        ...scopesInExp(exp.body),
      ]
      return [new ScopeTree(exp.range, binders, children)]
    }
    case 'match': {
      // The scrutinee is evaluated in the enclosing scope; each branch's
      // pattern variables are visible only within that branch's body, and each
      // where the pattern introduces it. The rest of a pattern refers to structs.
      const scrutineeScopes = scopesInExp(exp.scrutinee)
      const branchScopes = exp.branches.flatMap(({ pat, body }) => {
        const variables = patternIdentifiers(pat)
        return [
          ...variables.map((v) => new ScopeTree(v.range, [v], [])),
          new ScopeTree(body.range, variables, scopesInExp(body)),
        ]
      })
      return [...scrutineeScopes, ...branchScopes]
    }
  }
}

/**
 * @returns the scope tree for the program, rooted at the global scope
 */
export async function makeScopeTreeFromProgram(
  prog: A.Prog,
): Promise<ScopeTree> {
  // Ensure every imported file's symbols are in the DB before we build the tree.
  await SymbolDB.loadTransitiveImports(prog)
  const children = prog.flatMap((stmt) => {
    switch (stmt.tag) {
      case 'define':
      case 'defexport':
      case 'display':
        return scopesInExp(stmt.value)
      case 'stmtexp':
        return scopesInExp(stmt.expr)
      case 'export':
      case 'import':
      case 'struct':
        return []
    }
  })
  return new ScopeTree(
    rangeUnion(...prog.map((s) => s.range)),
    [...SymbolDB.topLevelNames(prog).values()],
    children,
  )
}
