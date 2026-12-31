import type { Fiber } from './fiber.js'
import type { Frame } from './frame.js'
import type { Category } from './renderers/index.js'
import { Range } from './range.js'
import { ICE, ScamperError } from './error.js'

///// Runtime values ///////////////////////////////////////////////////////////

/**
 * The field name of Scamper objects denoting that object's runtime tag. A symbol, so that
 * no map can have it: a program chooses the names of a map's keys, but only as strings.
 */
export const scamperTag: unique symbol = Symbol('scamperTag')

/** The field name of Scamper objects that are structs denoting that struct's kind. */
export const structKind: unique symbol = Symbol('structKind')

/** Identifiers name entities maintained at runtime. */
export type Id = string

/** Indices provide "fast names" of objects, in particular locals, at runtime. */
export type Idx = number

/**
 * Environments are collections of variable bindings. The overall runtime
 * environment captures three different scopes:
 *
 * + `imports`: the collection of imported module names
 * + `topLevel`: the collection of top-level (module-level) bindings
 * + `scope`: the innermost local scope, each linked to the one around it
 *
 * When resolving a (simple) variable name, we search in order of increasing
 * scope: local, top-level, and then imports.
 *
 * Environments are also _immutable_: operations return new environments rather
 * mutating the current environment.
 */
/**
 * Sentinel for a local binding that has been declared (its name is in scope)
 * but not yet assigned -- the transient state of a `let` binding whose value is
 * still being evaluated. Looking one up is a "referenced before defined"
 * runtime error; a thunk that captured the scope sees the value once filled.
 */
export const HOLE: unique symbol = Symbol('hole')

/** What `Env.lookupFree` gives for a name bound nowhere. */
export const UNBOUND: unique symbol = Symbol('unbound')

/**
 * A local scope: the bindings one call, `let` or `match` makes, inside the
 * scope it was made in. `values` is parallel to `names`, which is shared with
 * the code that made the scope. A `let` fills its `values` in place, so a
 * closure that captured the scope sees each binding once it is filled.
 */
export class Scope {
  constructor(
    readonly names: readonly string[],
    readonly values: (Value | typeof HOLE)[],
    readonly parent: Scope | undefined,
  ) {}

  /**
   * @returns where `name` is bound in this scope alone, or -1. A name bound
   *   twice, `(lambda (x x) ...)`, means its last binding.
   */
  indexOf(name: string): number {
    return this.names.lastIndexOf(name)
  }
}

export class Env {
  /**
   * What each name the module imported means: `x`, or `m.x` for one imported
   * under the name `m`. Worked out when the import runs, so a lookup does not
   * need to know where a name is from.
   */
  private readonly imported: ReadonlyMap<string, Value>
  /** What the module defines, which hides anything it imports. */
  private readonly own: ReadonlyMap<string, Value>
  /** The innermost local scope, or undefined outside every one. */
  readonly scope: Scope | undefined
  /**
   * The renderers for the values of the program with this top level, those it set
   * and those it imported, in the order to try them: the newest first.
   */
  readonly renderers: readonly ProgramRenderer[]
  /**
   * The files loaded so far, by name, whether this program imported them or
   * another file did. A program that starts from this environment, as a REPL
   * entry does, does not load them again.
   */
  readonly files: ReadonlyMap<string, Module>
  /**
   * The folder of the program, where the functions that it calls look for files.
   * It is the same in a file that it imports, whichever folder that is in.
   */
  readonly folder: string

  /** Constructs a new environemnt from the given maps */
  constructor(
    imported: ReadonlyMap<string, Value>,
    own: ReadonlyMap<string, Value>,
    scope: Scope | undefined,
    renderers: readonly ProgramRenderer[] = [],
    files: ReadonlyMap<string, Module> = new Map<string, Module>(),
    folder = '',
  ) {
    this.imported = imported
    this.own = own
    this.scope = scope
    this.renderers = renderers
    this.files = files
    this.folder = folder
  }

  /** The empty environment */
  static empty: Env = new Env(new Map(), new Map(), undefined)

  /**
   * @param name the (simple) name of the variable to look up
   * @return the value bound to this variable name or undefined if it does not
   *         exist
   */
  /**
   * Resolve a name without throwing: a found slot (which may be a HOLE for an
   * as-yet-unassigned local), or not-found. Used by get() and by the raiser,
   * which must tolerate holes.
   */
  lookup(
    name: string,
  ):
    | { found: true; slot: Value | typeof HOLE; local: boolean }
    | { found: false } {
    // A qualified name (`alias.member`) is never a local: binders can't be
    // qualified.
    if (!name.includes('.')) {
      // 1. Local scopes, innermost first
      for (let s = this.scope; s !== undefined; s = s.parent) {
        const i = s.indexOf(name)
        if (i >= 0) {
          return { found: true, slot: s.values[i], local: true }
        }
      }
    }
    const v = this.lookupFree(name)
    return v === UNBOUND ? { found: false } : { found: true, slot: v, local: false }
  }

  /**
   * @returns the value of `name` in the top level or the imports, ignoring
   *   the local scopes, or UNBOUND.
   */
  lookupFree(name: string): Value | typeof UNBOUND {
    // N.B., `has` as well: `void` *is* undefined.
    const own = this.own.get(name)
    if (own !== undefined || this.own.has(name)) return own
    const imported = this.imported.get(name)
    return imported !== undefined || this.imported.has(name) ? imported : UNBOUND
  }

  /**
   * Whether `name` resolves to a *local* binding (a parameter, or a `let`'s)
   * rather than to a top-level, imported, or qualified one. Library code uses
   * this to tell a function it named itself from one its caller handed it
   * (see VarHandler).
   */
  isLocal(name: string): boolean {
    const r = this.lookup(name)
    return r.found && r.local
  }

  /**
   * @param name the (simple) name of the variable to look up
   * @return the value bound to this variable name
   */
  get(name: string): Value {
    const r = this.lookup(name)
    if (!r.found) {
      throw new ScamperError(
        'Runtime',
        `Attempted to look up variable "${name}" but it is not bound in this environment!`,
      )
    }
    if (r.slot === HOLE) {
      throw new ScamperError(
        'Runtime',
        `Variable "${name}" is referenced before it is defined`,
      )
    }
    return r.slot
  }

  /** @returns the names, such as `img.circle`, that `name` was imported under. */
  qualifiedNamesOf(name: string): string[] {
    return [...this.imported.keys()].filter((key) => key.endsWith(`.${name}`))
  }

  /** @returns the top-level bindings of this environment, in the order made. */
  getTopLevel(): [string, Value][] {
    return [...this.own]
  }

  /**
   * Push a fresh innermost scope declaring each of `names` as a HOLE (in scope
   * but unassigned). `assign` later fills the holes. Used by `let`.
   */
  declareScope(names: readonly string[]): Env {
    return this.withScope(new Scope(names, names.map(() => HOLE), this.scope))
  }

  /**
   * Fill a declared binding in place, mutating the scope object so that any
   * closure that captured it sees the value. Assigns to the innermost scope
   * that declares `name`.
   */
  assign(name: string, value: Value): void {
    for (let s = this.scope; s !== undefined; s = s.parent) {
      const i = s.indexOf(name)
      if (i >= 0) {
        s.values[i] = value
        return
      }
    }
    throw new ICE('Env.assign', `assigned undeclared local "${name}"`)
  }

  /**
   * @returns the local value at `index` in the scope `depth` out from the
   *   innermost: where resolve.ts found `name` to be bound.
   * @throws ICE if `name` is not there, which is a bug in resolve.ts.
   */
  localAt(depth: number, index: number, name: string): Value | typeof HOLE {
    let s = this.scope
    for (let d = depth; d > 0 && s !== undefined; d--) {
      s = s.parent
    }
    if (s?.names[index] !== name) {
      throw new ICE('Env.localAt', `"${name}" is not at its resolved slot`)
    }
    return s.values[index]
  }

  /**
   * @returns this environment with `scope` as its innermost local scope, in
   *   place of the one it has (a callee's, or a closure's, for raising it).
   */
  withScope(scope: Scope | undefined): Env {
    return new Env(this.imported, this.own, scope, this.renderers, this.files, this.folder)
  }

  /** @returns this environment with `files` as the ones loaded. */
  withFiles(files: ReadonlyMap<string, Module>): Env {
    return new Env(this.imported, this.own, this.scope, this.renderers, files, this.folder)
  }

  /** @returns this environment for a program in `folder`. */
  withFolder(folder: string): Env {
    return new Env(this.imported, this.own, this.scope, this.renderers, this.files, folder)
  }

  /**
   * @param name the (simple) name of the variable to look up
   * @return true iff the variable is bound in this environment
   */
  has(name: string): boolean {
    return this.lookup(name).found
  }

  /** Import `lib`: its exports become reachable by their own names. */
  extendWithImport(lib: Module): Env {
    return this.withImport(lib, lib.bindings)
  }

  /**
   * Import `lib` under the qualified name `alias`: its exports become reachable
   * only as `alias.member`, never injected unqualified into scope.
   */
  extendWithQualifiedImport(alias: string, lib: Module): Env {
    return this.withImport(lib,
      [...lib.bindings].map(([x, v]): [string, Value] => [`${alias}.${x}`, v]))
  }

  /**
   * @param names what `lib` exports, by the names it is to have here. The newest
   *   meaning of a name wins, so they replace those that are here already.
   */
  private withImport(lib: Module, names: Iterable<[string, Value]>): Env {
    const imported = new Map(names)
    return new Env(
      new Map([...this.imported, ...imported]),
      // A definition can only be the older one if an earlier program made it,
      // such as the last entry of a REPL.
      new Map([...this.own].filter(([x]) => !imported.has(x))),
      this.scope,
      this.importRenderers(lib),
      this.files,
      this.folder,
    )
  }

  extendWithTopLevel(...bindings: [string, Value][]): Env {
    return new Env(
      this.imported,
      new Map([...this.own, ...bindings]),
      this.scope,
      this.renderers,
      this.files,
      this.folder,
    )
  }

  /** @returns this environment with `renderer` ahead of the ones it has. */
  extendWithRenderer(renderer: ProgramRenderer): Env {
    return new Env(
      this.imported,
      this.own,
      this.scope,
      [renderer, ...this.renderers],
      this.files,
      this.folder,
    )
  }

  /**
   * @returns the renderers with those of `lib` first, and not a second time if
   *   they were here already. They are copies, told apart from those of every
   *   other import: runs share the libraries, and a renderer that is too slow in
   *   one is stopped there only (see `stopped` in program-renderers.ts).
   */
  private importRenderers(lib: Module): ProgramRenderer[] {
    const isFromLib = (r: ProgramRenderer) =>
      lib.renderers.some((s) =>
        s.category === r.category && s.accepts === r.accepts && s.render === r.render)
    return [
      ...lib.renderers.map((r) => ({ ...r })),
      ...this.renderers.filter((r) => !isFromLib(r)),
    ]
  }

  /** Push a new innermost local scope containing `locals`. */
  extendWithLocals(...locals: [string, Value][]): Env {
    return this.pushScope(locals)
  }

  /** Push a new innermost local scope with the given bindings. */
  pushScope(bindings: [string, Value][]): Env {
    return this.withScope(new Scope(
      bindings.map(([name]) => name),
      bindings.map(([, value]) => value),
      this.scope,
    ))
  }

  /** Drop the innermost local scope (inverse of {@link pushScope}). */
  popScope(): Env {
    return this.withScope(this.scope?.parent)
  }

  /** Replace all local scopes with a single scope holding `locals`. */
  extendReplacingLocals(...locals: [string, Value][]): Env {
    return this.withScope(undefined).pushScope(locals)
  }
}

/** A renderer that a program set with `set-renderer!` (see program-renderers.ts). */
export interface ProgramRenderer {
  category: Category
  /** The function that says which values it is for. */
  accepts: Value
  /** The function that gives what to show in place of one. */
  render: Value
}

/** A module is a collection of importable top-level definitions. */
export class Module {
  /** The module's exported bindings -- what an importer sees. */
  bindings: Map<string, Value>
  /**
   * The module's FULL top-level bindings, including non-exported private
   * helpers, for tests that check those too; the importer never sees these.
   * Undefined ⇒ treat as equal to `bindings` (the module has no privates).
   */
  allBindings?: Map<string, Value>
  /** The renderers that importing the module brings along. */
  renderers: readonly ProgramRenderer[] = []

  constructor() {
    this.bindings = new Map()
  }

  registerValue(name: string, v: Value) {
    this.bindings.set(name, v)
  }

  /**
   * @returns one module holding all that `mods` hold. A later module's binding
   *   wins, except that one module's private name never hides another's export.
   */
  static fromLibs(...mods: Module[]): Module {
    const ret = new Module()
    for (const lib of mods) {
      for (const [name, value] of lib.bindings) {
        ret.registerValue(name, value)
      }
    }
    ret.allBindings = new Map([
      ...mods.flatMap((lib) => [...(lib.allBindings ?? lib.bindings)]),
      ...ret.bindings,
    ])
    ret.renderers = mods.toReversed().flatMap((lib) => lib.renderers)
    return ret
  }
}

/**
 * Where a piece of running code came from.
 *
 * + `user` -- the program the student is running.
 * + `import` -- a file they imported (`(import "helpers.scm")`).
 * + `builtin` -- a builtin library, loaded by src/lib/index.ts.
 *
 * Two things read it. It seeds a frame's `hidden` flag, so a reduction trace
 * steps *over* (not into) a call into anything that is not `user`: the call
 * reduces atomically, tail calls and all, and its internals stay hidden (see
 * Fiber.isHidden, which is what src/scheme/trace.ts actually tests). The
 * exceptions are the library functions that unfold into an expression, such as
 * `map` (src/scheme/unfold.ts). And only
 * `builtin` code skips a contract check on the library functions it names (see
 * VarHandler): an imported file is stepped over just the same, but it is still
 * the student's own code, so its mistakes must still be caught.
 */
export type CodeOrigin = 'user' | 'import' | 'builtin'

/** Tagged objects are Scamper values with a queryable runtime identity. */
export interface TaggedObject {
  [scamperTag]: string
}

/** A closure is a tagged object that bundles a function with its captured environment. */
export interface Closure extends TaggedObject {
  [scamperTag]: 'closure'
  params: Id[]
  code: Blk
  // The innermost local scope where the closure was made, by reference: a
  // binding filled after this closure is created (letrec) is visible through
  // the shared scope objects. Undefined for one made outside every scope.
  scope: Scope | undefined
  restParam?: string
  // N.B., call is required so that Javascript code can call Scamper closures similarly
  // to Javascript functions. Since closures are generated during runtime, the underlying
  // Machine can be referenced by call to perform evaluation.
  call: (...args: Value[]) => Value
  name?: Id
  // The derived form this closure's lambda was written as, copied from the
  // `cls` op that built it, so a trace showing the closure sugars back to what
  // the student wrote -- `#(* % 2)` rather than `(lambda (%1) (* %1 2))`.
  provenance?: Provenance
  // Where this closure's code came from; 'user' when omitted. See CodeOrigin.
  origin?: CodeOrigin
  // The imported file this closure was written in, if any (see Frame.modName).
  // Undefined for the program's own closures -- the file the editor is showing
  // -- and for the standard library's, which report their caller's site.
  modName?: string
  // The value this closure checks the contract of, when it is a contract
  // wrapper generated from a docstring (see src/scheme/contract.ts). Library
  // code naming the function gets this instead, skipping the checks (see
  // VarHandler) -- they exist to describe a *student's* mistake at their own
  // call site, and re-running them on every internal step of `map` buys
  // nothing.
  contractTarget?: Value
  // A contract wrapper's parameter predicates as data, so applyFn can run the
  // checks natively instead of interpreting the wrapper (see ContractSpec).
  contract?: ContractSpec
  // `contract` resolved to a native check on first use, or null if it cannot
  // be (see src/lpm/native-contract.ts). Undefined until first use.
  nativeCheck?: NativeCheck | null
  // The program of the module this closure was written in, when that is an
  // imported file or a library. The closure resolves its free names against
  // that program's top level, wherever it is called from (applyFn): it sees the
  // module's private names and imports, and nothing its importer defines or
  // imports can take their place. Undefined for a closure of the program being
  // run, which resolves them against the running fiber's top level.
  home?: Home
}

/** The program of a module (a Fiber): the top level its closures see. */
export interface Home {
  topLevelEnv: Env
}

/**
 * A contract predicate: the name it is bound to, or one of the two combinators
 * a docstring builds from such names, `(or/p p ...)` and `(list-of p)`.
 */
export type PredSpec = string | { or: PredSpec[] } | { listOf: PredSpec }

/**
 * A docstring's parameter predicates as plain data -- what a contract wrapper
 * checks before calling the function it guards (see scheme/contract.ts).
 */
export interface ContractSpec {
  params: PredSpec[]
  optParams: PredSpec[]
  restParam?: PredSpec
}

/**
 * A contract checked natively: the arguments to hand the guarded function, or
 * undefined if the wrapper must run instead and report the violation.
 */
export type NativeCheck = (args: Value[]) => Value[] | undefined

/** A char is a tagged object that captures a single character (a one-character string). */
export interface Char extends TaggedObject {
  [scamperTag]: 'char'
  value: string
}

// NOTE: to maximize interoperability, a struct is an object with at least
// a ##scamperTag## and ##kind## field. The rest of the fields are the fields of the
// the struct.
//
// An invariant of a Scamper struct is that the order of arguments of a struct's
// constructor is the property order of the corresponding object, i.e., the
// order in which the fields are defined.
//
// Additionally, fields denoted with ##...## are considered _internal_ fields that
// are not part of the struct's arguments.
export interface Struct extends TaggedObject {
  [scamperTag]: 'struct'
  [structKind]: string
  [key: string]: Value
  [key: number]: never
}

/** A Scamper vector is a Javascript array of values. */
export type Vector = Value[]

/** A Scamper function is either a closure or a raw Javascript function. */
export type JsFunction = (...args: Value[]) => Value
export type ScamperFn = Closure | JsFunction

/**
 * Calls a ScamperFn function with the provided arguments
 * @deprecated We will disallow Javascript code from calling Scamper code
 *             in the near future. Code that uses callScamperFn will need
 *             to be rewritten in Scamper.
 */
export function callScamperFn(_fn: ScamperFn, ..._args: Value[]): Value {
  throw new ScamperError(
    'Runtime',
    'Javascript library functions can no longer call Scamper functions',
  )
}

/** Raw Javascript values are any Javascript object. */
export type Raw = object

/** Values are the core datatype manipulated by LPM programs. */
export type Value =
  | number
  | boolean
  | string
  | null
  | undefined
  | Vector
  | TaggedObject
  | ScamperFn
  | Raw

// N.B., We follow Clojure's lead and distinguish between pairs and lists
// explicitly. While they are defined as algebraic datatypes, pairs and lists
// are common enough that are "built-in" datatypes to the runtime.

/**
 * A pair is an algebraic datatype with a first and second component.
 */
export interface Pair extends Struct {
  [scamperTag]: 'struct'
  [structKind]: 'pair'
  fst: Value
  snd: Value
}

/**
 * A (non-empty) cons cell is an algebraic datatype representing a non-empty list
 * with a head and tail. The tail, itself, must be a list.
 */
export interface Cons extends Struct {
  [scamperTag]: 'struct'
  [structKind]: 'cons'
  head: Value
  tail: List
}

/** A list is either empty (null) or non-empty (cons) */
export type List = null | Cons

///// The Little Pattern Machine language //////////////////////////////////////

// Records that a node was inserted by expanding a derived form (expansion.ts):
// codegen copies it from the AST onto the op, raise copies it back, and sugaring
// uses it to recover the derived form exactly (no heuristics). Undefined on
// nodes that came straight from the parser. `anon-fn` tags the `lambda` an
// anonymous function `#(...)` expands to, so sugaring can recover the `#(...)`.
export type Provenance =
  | 'and'
  | 'or'
  | 'begin'
  | 'cond'
  // Tags the innermost `if` of a `cond` that ends in an `[else ...]` clause --
  // the one whose else-branch is that clause's body rather than the next clause
  // or the fall-through error. Sugaring needs the two told apart, since an else
  // body may itself be a `cond` (#639).
  | 'cond-else'
  | 'anon-fn'
  // Tags the `(##mkVec## ...)` a vector literal `[...]` expands to, and the
  // `(##mkObj## ...)` a map literal `{...}` expands to, so sugaring recovers
  // the bracket/brace form exactly.
  | 'vector-lit'
  | 'obj-lit'
  // Tags the (define ...) and (export ...) that a (define-export ...) expands
  // to, so sugaring can recover the define-export exactly (see sugar.ts). This
  // one only ever tags statements (Define/Export), never an LPM op.
  | 'define-export'

export interface Lit {
  tag: 'lit'
  value: Value
  range: Range
  provenance?: Provenance
}
export interface Var {
  tag: 'var'
  name: string
  range: Range
  // Where `name` is bound, worked out when the program is loaded (resolve.ts)
  // and never serialized: `depth` scopes out from the innermost, at `index`
  // in that scope, or `depth` -1 for a name no local scope binds. Undefined
  // in an op nothing has resolved, which is looked up by name.
  depth?: number
  index?: number
}
export interface Cls {
  tag: 'cls'
  params: string[]
  body: Blk
  name?: string
  range: Range
  restParam?: string
  provenance?: Provenance
}
export interface Ap {
  tag: 'ap'
  numArgs: number
  range: Range
  provenance?: Provenance
}
// `match` tests one branch per step, to keep the work quantum small: `idx`
// says which branch to test next, and a branch that fails to match re-enters
// at `idx + 1`. As with `Let.idx`, a running frame keeps the real count in its
// cursor (Frame.opIdx), and `idx` is 0 in every program: a compiled program is
// shared by every run, every call and every fiber in the session, so a count
// written onto the op would outlive the match that moved it. Only the copy a
// frame reads back for raise.ts carries one (Frame.remainingOps).
export interface Match {
  tag: 'match'
  branches: [Pat, Blk][]
  range: Range
  // The branch to test next; 0 on the initial run.
  idx: number
}
// `let` is letrec: a single scope holds every binder, declared as HOLEs, then
// filled left-to-right as the value sub-blocks evaluate (each may reference any
// binder -- a still-HOLE one is a "referenced before defined" error unless
// deferred in a thunk). `idx` counts the bindings already assigned; as with
// `Match.idx`, the frame's cursor holds it while the `let` runs, so recursion
// through a binding value is re-entrancy-safe. codegen emits a trailing
// `pop-scope`. `if`/`match` linearize their core forms directly too; `match` is
// likewise followed by a `pop-scope`.
export interface Let {
  tag: 'let'
  bindings: { pat: Pat; value: Blk; failMsg?: string }[]
  body: Blk
  range: Range
  // Number of bindings already assigned; 0 on the initial (declaring) run.
  idx: number
  provenance?: Provenance
  // Every binding's pattern variables, in order: the names of the scope the
  // `let` makes (see letScopeNames). Set when the program is loaded
  // (resolve.ts) and never serialized.
  scopeNames?: readonly string[]
}
export interface If {
  tag: 'if'
  thenB: Blk
  elseB: Blk
  range: Range
  provenance?: Provenance
}
// N.B., what the surface `??` lowers to: executing it raises "Hole encountered
// in program!" at `range`. Nothing makes it lazy: an op in a branch that is not
// taken is simply never executed, which is the whole of why a hole costs
// nothing until reached. Unrelated to the HOLE sentinel above, which marks an
// unassigned binder rather than a place in the program. It is an op rather than
// a call to a primitive so that a hole is atomic -- its error names the hole's
// own source range, and a reduction trace never shows a function behind it.
export interface Hole {
  tag: 'hole'
  range: Range
}
export interface PopScope {
  tag: 'pop-scope'
  range: Range
}
export interface ApSpread {
  tag: 'ap-spread'
  range: Range
}
// N.B., push-handler/pop-handler bracket the guarded thunk in `with-handler`'s
// closure body. push-handler installs the handler (recording the frame/value-
// stack depth to unwind to); on a raised ScamperError the fiber unwinds to that
// depth and applies the handler (see Fiber.handleError). pop-handler is the
// normal-completion path: it uninstalls the handler and drops the (now-unused)
// handler value, leaving the guarded result on the stack. That with-handler's
// arguments are procedures is enforced by its prelude contract, before
// push-handler runs -- replacing the old check-fn op.
export interface PushHandler {
  tag: 'push-handler'
  range: Range
}
export interface PopHandler {
  tag: 'pop-handler'
  range: Range
}

/**
 * Observes a run from outside the program. It must not change the run, but may
 * set whether a trace shows the frame (Frame.hidden).
 */
export type ProbeFn = (frame: Frame, fiber: Fiber) => void

// N.B., tells something outside the program that a run has got this far, as the
// Values panel needs (src/scheme/recorder.ts), and as a trace does to work out
// part of an expression in one step (src/scheme/unfold.ts). An op rather than a call to a
// native, so that nothing about the program's own calls, scopes or errors
// changes for being watched. Never in a program that is written out.
export interface Probe {
  tag: 'probe'
  fn: ProbeFn
  range: Range
}

export type Ops =
  | Lit
  | Var
  | Cls
  | Ap
  | Match
  | Let
  | If
  | Hole
  | PopScope
  | ApSpread
  | PushHandler
  | PopHandler
  | Probe
export type Blk = Ops[]

export interface Disp {
  tag: 'disp'
  expr: Blk
  range: Range
}
export interface Import {
  tag: 'import'
  name: string
  kind: 'builtin' | 'file'
  range: Range
  // When set, the module is imported under this qualified name (alias): its
  // bindings are reachable only as `alias.<name>` (see Env.extendWithQualifiedImport),
  // not injected unqualified. Absent for the plain (import m) form.
  alias?: string
}
export interface Define {
  tag: 'define'
  name: string
  expr: Blk
  range: Range
}
export interface StmtExp {
  tag: 'stmtexp'
  expr: Blk
  range: Range
}
// Records names the running module exports (see Fiber). A module exports only
// the names its export statements name; a program with none exports nothing.
export interface Export {
  tag: 'export'
  names: string[]
  range: Range
}
export type Stmt = Disp | Import | Define | StmtExp | Export
export type Prog = Stmt[]

export interface PWild {
  tag: 'pwild'
  range: Range
}
export interface PLit {
  tag: 'plit'
  value: Value
  range: Range
}
export interface PVar {
  tag: 'pvar'
  name: string
  range: Range
}
/** A constructor pattern: names a struct, or `list` or `vector` (see `pMatch`). */
export interface PCtor {
  tag: 'pctor'
  name: string
  args: Pat[]
  range: Range
}
/** A vector pattern: matches an array of exactly `args.length` elements. */
export interface PVec {
  tag: 'pvec'
  args: Pat[]
  range: Range
}
export type Pat = PWild | PLit | PVar | PCtor | PVec
