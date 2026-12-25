# Scamper language reference

The surface syntax below is what `src/scheme/syntax.grammar` accepts, read into the AST of `src/scheme/ast.ts`.
`src/scheme/expansion.ts` then rewrites the derived forms away, leaving the core.
The runtime language is defined in `src/lpm/lang.ts`.

## Surface syntax

~~~
pat ::= _
      | <identifier>
      | <number> | <boolean> | <char> | <string> | null
      | ( pat1 ... patk )               ; constructor pattern
      | [ pat1 ... patk ]               ; vector pattern

paramlist ::= ( x1 ... xk ) | ( x1 ... xk & x ) | ( & x )

expr ::= <identifier>
       | <number> | <boolean> | <char> | <string> | null
       | [ expr1 ... exprk ]                        ; vector literal
       | { key1 val1 ... keyn valn }                ; map literal
       | # ( expr )                                 ; anonymous function
       | ??                                         ; hole
       | ( expr1 ... exprk )                        ; application
       | ( lambda paramlist expr )
       | ( if expr1 expr2 expr3 )
       | ( let ( [ pat1 expr1 ] ... [ patk exprk ] ) expr )
       | ( match expr [ pat1 expr1 ] ... [ patk exprk ] )
       | ( and expr1 ... exprk )
       | ( or expr1 ... exprk )
       | ( begin expr1 expr2 ... exprk )
       | ( cond [ expr11 expr12 ] ... [ exprk1 exprk2 ] )
       | ( cond [ expr11 expr12 ] ... [ else expr ] )

stmt ::= ( import <identifier> ) | ( import <identifier> <identifier> )
       | ( import <string> ) | ( import <string> <identifier> )
       | ( define <identifier> expr )
       | ( define-export <identifier> expr )
       | ( export x1 ... xk )
       | ( display expr )
       | ( struct <identifier> ( x1 ... xk ) )
       | expr

prog ::= stmt1 ... stmtk
~~~

There is no `quote`, and no `'` shorthand.
`null` is the empty list. It is spelled as an identifier but reads as a literal, as does `()`, in an expression or a pattern.
`else` is a reserved word, written only as the head of a `cond`'s last clause.
A list is built with `list`, and a vector with the `[...]` literal.
A constructor pattern names a struct, `list`, or `vector`: `(list x y)` matches a list of exactly two elements, and `(vector x y)` means `[x y]`.
A pattern that names anything else, or that has more or fewer parts than its struct has fields, never matches.
The editor and `--check` warn about both, though not about the number of parts for most structs of the libraries, whose fields are not listed in `src/lib/structs.ts`.

Like Clojure, brackets are not interchangable and each have their own meaning.
`(...)` is an application or special form, `[...]` is a vector—or, in a pattern, a vector pattern—except in the fixed `[pattern expression]` positions of `let`, `match`, and `cond`.
`{...}` is a map literal, whose elements read as alternating keys and values; an odd number of them is an error, checked in `src/scheme/lezer-bridge.ts` rather than by the grammar.

An identifier may be a one-level *qualified* name: two names joined by a single `.`, such as `img.outlined-square`, referring to a binding through an imported module's alias.
Exactly one `.` is allowed, so `a.b.c` is not a single name, and a qualified name may only be a reference, never a binder.

`#(...)` is a Clojure-style anonymous function.
Its parameters are the `%k` markers appearing in the body — `%` is `%1`, and the arity is the largest index referenced — with `%&` as an optional rest parameter.
The body is an ordinary expression, so any parenthesized form may appear: `#(+ %1 1)`, `#(let ([x 1]) (+ x %))`.

`&` in a parameter list separates the fixed parameters from a rest parameter.

`??` is a *hole*: a placeholder for an expression not yet written.
Reaching one raises "Hole encountered in program!", so a hole in a branch that is not taken costs nothing—`(if #t 1 ??)` is `1`, and a function whose body is a hole is fine until it is called.
It is an atomic form rather than a parenthesized one, so it is written bare (`(+ 1 ??)`); `(??)`, the spelling from when `??` was a nullary library procedure, still raises, since a head is evaluated before its call.
The spelling is exactly two question marks, and it is a reserved word: `???` is an ordinary identifier rather than a hole (so it fails with "Variable not found: ???"), and `(define ?? 5)` is a parse error.
The error carries the hole's own range even when the hole is reached from inside a library procedure—`(map (lambda (x) ??) (list 1 2))` blames the lambda body, not `map`—because `HoleHandler` (`src/lpm/handlers/op-handlers.ts`) falls back to the frame's call range only for a frame running builtin code, and a lambda the student wrote is user code wherever a library applies it.

A file's imports come before everything else in it; one after another statement is a parse error.
Before a program's first statement runs, `src/lpm/load.ts` reads and runs every file it imports, itself or through another file, each of them once.
If one is missing, does not parse, has an error as it runs, or imports a file that imports it, that is reported and the program does not run.
A file is looked up in the folder of the file that imports it, and one outside of that folder is a parse error (#570).
The parser puts its full name in the `import`, so a file has one name wherever it is imported.
Library functions that take a file name, such as `file->string`, start from the folder of the program instead (`Env.folder`), also when an imported file calls them.
An environment holds the files loaded so far (`Env.files`), so a REPL entry, or a reading that continues another, shares those of the program before it.

A one-argument `import` injects a module's exported names into the current scope.
A two-argument `import` binds the module under a qualified name instead: its exports are reachable only as `<alias>.<name>` and are not injected into scope.
A module exports only the names its `export` statements list, taking their union; a module with no `export` statement exports nothing.
It may export a name that it imported, which passes it on; one that is not defined is an error when the module is imported.
The newest meaning of a name wins: a file's own definitions over its imports, and in a REPL, an import over an earlier entry's definition.
A function looks its free names up in the module it was written in (`Closure.home`), so it sees what its own file defines and imports, and nothing of the program that calls it.

## Core forms

Expansion leaves eight expression forms:

~~~
expr ::= <identifier>
       | <number> | <boolean> | <char> | <string> | null
       | ??
       | ( expr1 ... exprk )
       | ( lambda paramlist expr )
       | ( if expr1 expr2 expr3 )
       | ( let ( [ pat1 expr1 ] ... [ patk exprk ] ) expr )
       | ( match expr [ pat1 expr1 ] ... [ patk exprk ] )

stmt ::= ( import ... ) | ( define <identifier> expr ) | ( export x1 ... xk )
       | ( display expr ) | expr
~~~

Patterns are not expanded and keep the full surface set.

## Derived forms

Each of these is rewritten by `src/scheme/expansion.ts`.
Every rewritten node except `struct`'s is tagged with the form it came from, so a reduction trace can recover the original spelling rather than guess at it.

~~~
(and expr1 ... exprk)
  = (if expr1
      ...
        (if exprk #t #f)
      ...
      #f)

(or expr1 ... exprk)
  = (if expr1 #t
      ...
        (if exprk #t #f))

(begin expr1 ... exprk)
  = (let ([_ expr1])
      ...
        (let ([_ expr(k-1)]) exprk))

(cond [expr11 expr12] ... [exprk1 exprk2])
  = (if expr11 expr12
      ...
        (if exprk1 exprk2 (##error## "No matching clause in cond")))

(cond [expr11 expr12] ... [else expr])
  = (if expr11 expr12
      ...
        expr)

#(body)
  = (lambda (%1 ... %m [& %&]) body)
      where m is the largest %k referenced in body

[expr1 ... exprk]
  = (##mkVec## expr1 ... exprk)

{key1 val1 ... keyn valn}
  = (##mkObj## key1 val1 ... keyn valn)

(define-export x expr)
  = (define x expr)
    (export x)

(struct S (f1 ... fk))
  = (define S  (##mkCtorFn## "S" ["f1" ... "fk"]))
    (define S? (##mkPredFn## "S"))
    (define S-f1 (##mkGetFn## "S" "f1"))
    ...
    (define S-fk (##mkGetFn## "S" "fk"))
~~~

A falling-through `cond` raises rather than producing void (#336).
The `##...##` names are runtime primitives from `src/js/runtime/` rather than prelude bindings, so a derived form does not depend on what the user has bound. The shape is reserved: a program may neither bind nor reference one, so only `src/lib/runtime.scm`, which defines them, may spell them.

## The runtime

### Values

Scamper values are Javascript values.
`scamperTag` and `structKind` are the names of two fields, the string constants `'##scamperTag##'` and `'##structKind##'` exported by `src/lpm/lang.ts`; see `docs/library-development.md` for using them from a library.

~~~typescript
type Id = string

type Value = number | boolean | string
           | null       // the empty list
           | undefined  // void
           | Value[]    // vectors
           | Function   // raw Javascript functions
           | { [scamperTag]: 'char', value: string }  // chars
           | Closure
           | { [scamperTag]: 'struct', [structKind]: string, [field: string]: Value }  // structs
           | { [scamperTag]: 'struct', [structKind]: 'pair', fst: Value, snd: Value }  // pairs
           | { [scamperTag]: 'struct', [structKind]: 'cons', head: Value, tail: List } // cons cells
           | { [key: string]: Value }  // maps, built by a {...} literal
           | object     // opaque host objects, such as an HTML element

interface Closure {
  [scamperTag]: 'closure'
  // the function
  params: Id[], restParam?: Id, code: Blk, scope: Scope | undefined, name?: Id
  call: (...args: Value[]) => Value
  // where it came from
  provenance?: Provenance, origin?: CodeOrigin, modName?: string, home?: Home
  // set on a contract wrapper only (src/scheme/contract.ts)
  contractTarget?: Value, contract?: ContractSpec, nativeCheck?: NativeCheck | null
}
~~~

### The zipper

A compiled program is a tree of blocks.
A block (`Blk`) is a list of ops run in order, and `cls`, `if`, `let` and `match` hold their sub-expressions as nested blocks: there are no jumps.
How a compiled program is written down, for the precompiled standard library, is specified in `docs/lpm-format.md`.

A program runs as a stack of frames (`src/lpm/frame.ts`), one per call, and each frame is a *zipper* over the expression it is evaluating.
Its value stack holds the results of the sub-expressions already evaluated, which is what lies behind the focus.
Its cursors hold the ops still to run, which is what lies ahead: each is a position in one of the program's own blocks, innermost last, so entering a block copies nothing.
A step moves the focus by one op.
Because both halves are kept, a frame can be read back as an expression at any step, which is what tracing does (`src/scheme/raise.ts`, through `Frame.remainingOps`).

The ops are the `Ops` union in `src/lpm/lang.ts`, and the handler for each is in `src/lpm/handlers/`.
Each is annotated with the values it pops from and pushes onto the frame's value stack; for `if`, `let` and `match` the push is the value their chosen block leaves.

~~~
op ::= lit(value)                          [0/1]
     | var(name)                           [0/1]
     | cls(params, restParam, body, name)  [0/1]
     | ap(numArgs)                         [k+1/1]  ; the function, then k arguments
     | ap-spread                           [2/1]    ; a function and a list of arguments
     | let(bindings, body)                 [0/1]    ; each binding is {pat, value, failMsg}
     | if(thenB, elseB)                    [1/1]
     | match(branches)                     [1/1]    ; each branch is [pat, Blk]
     | hole                                [0/0]    ; always raises
     | pop-scope                           [0/0]
     | push-handler                        [0/0]    ; reads the handler and thunk on top
     | pop-handler                         [2/1]    ; drops the handler under the result
     | probe(fn)                           [0/0]    ; observes the run, or hides part of it from a trace

stmt ::= define(name, expr) | disp(expr) | stmtexp(expr)
       | import(name, kind, alias)                  ; kind is builtin or file
       | export(names)

pat ::= pwild | plit(value) | pvar(name) | pctor(name, args) | pvec(args)
~~~

`let` is `letrec`: one scope declares every binder, which the value blocks then fill from left to right.
`match` tests one branch per step.
Both are followed by a `pop-scope`, and both have a count, `idx`, saying how far they have got.
It is 0 in a compiled program, since one compiled program is shared by every run: a running `let` or `match` keeps its count in the frame's cursor (`Frame.opIdx`), and only the copy a frame reads back for tracing carries it.

Each call, `let` and `match` branch makes a *scope*, an array of values beside the names that code binds, linked to the scope it was made in (`Scope` in `src/lpm/lang.ts`).
A call's scope holds its arguments; a closure keeps the scope it was made in.
Because the names a scope holds are fixed by the code that makes it, where a local variable will be found is a fact about the program: so many scopes out, at such an index.
`src/lpm/resolve.ts` works it out when a program is loaded, at the end of codegen and of `deserializeProg`, and writes it onto each `var` op as `depth` and `index`, so a local is read from its slot rather than searched for.
The name stays on the op, for tracing and errors.
A name no local scope binds is found in the top level, or else in the one table that holds every imported name (`Env.lookupFree`).
Loading is the only time a program is written to: running it never is (#480).

Every op, statement and pattern carries a `range`, its span in the source, for error locations.
`lit`, `cls`, `ap`, `let` and `if` may also carry a `provenance`: the derived form they were expanded from, which lets a trace show what the student wrote.

A closure records its `origin`: `user` for the program itself, `import` for a file it imported, `builtin` for the standard library.
Origin decides which frames a trace hides and which calls skip a contract check; see `CodeOrigin` in `src/lpm/lang.ts`.
In a traced run, a call to one of a few library functions, such as `map`, runs an expression equal to it instead, so that the trace can show its steps (`src/scheme/unfold.ts`).
A frame also keeps the call it is running and the one that led to it, with their arguments, for an error to show (`src/lpm/calls.ts`).

`HOLE` in `src/lpm/lang.ts` is the value of a `let` binder not yet assigned.
It lives only in a running scope, never in a program, and is unrelated to the `hole` op that `??` lowers to.

### Why a zipper

LPM stays a zipper rather than becoming a flat bytecode, on measurement (#489):

+ An op costs 150 to 190 ns whatever the program, and the scheduler added about half again until #791.
  Almost none of that is the representation: it is dispatch, splicing arguments off the value stack, looking names up through scope maps, allocating a call's frame, and a library call's own dispatch.
  The one cost the representation causes, copying a block onto a frame, is 4% of a tail loop, and a cursor into the block removed it (#792).
+ Fixing those inside the zipper made a prototype 3.1 to 3.4 times faster than the scheduler ran programs then.
  A flat bytecode sharing that prototype's resolver, natives and calls added 1.1 times when stepped one op at a time, which is how tracing and step mode run, and 1.3 to 1.5 times in bursts.
+ A bytecode would cost tracing its direct read-back: a program counter does not say which sub-expressions are done, so a trace would need the tree kept beside it, or a second interpreter.

A 1,000,000-iteration tail loop, in Node.
The first five rows are as #489 measured them; the last two are after #791 to #793, against main measured beside them (3,435 ms).
Each item below was measured against the commit before it, in a run of its own, so its times differ from these by a few percent.

| Interpreter | Time | Against main then |
|---|---|---|
| Main, on the scheduler | 3,254 ms | 1.0x |
| Main, stepped in a bare loop | 2,106 ms | 1.5x |
| A zipper with the fixes below (prototype) | 998 ms | 3.3x |
| A flat bytecode, stepped (prototype) | 909 ms | 3.6x |
| A flat bytecode, in bursts (prototype) | 726 ms | 4.5x |
| #791 to #793, on the scheduler | 1,772 ms | 1.9x |
| #791 to #793, stepped in a bare loop | 1,120 ms | 3.1x |

Over nine compute-bound programs (recursion, folds, `let` and `match` loops, `map`, `sort`, strings and pixels), the three together are worth 1.75 to 2.2 times in Node and 1.47 to 1.72 times in Chromium, with identical output.

The work that matters, in order of value for effort:

1. **The scheduler** (done, #791): no `await` after a step that has nothing to emit, worth 1.16 to 1.24 times on every compute-bound program in Node (the tail loop: 3,421 to 2,783 ms) and 1.09 to 1.14 times in Chromium, whose `await` is cheaper.
   More than a third of what it still adds over a bare loop is reading the clock after every step that may have applied a native, which is what keeps a quantum short when a native is slow.
2. **Zipper execution:** frames keeping a cursor into each block, local variables resolved to slots when a program is loaded (names kept, for tracing), array scopes, and cheaper calls, worth about 2 times more.
   Done (#792): 1.65 to 2.1 times faster stepped in a bare loop, which leaves the scheduler out (the tail loop: 2,133 to 1,186 ms).
3. **Library calls** (done, #793): a value's tag tested with `in` or read as a field rather than through a call to `hasOwnProperty`, which was most of a library call's dispatch, and a two-number path in `+`, `-`, `*` and the comparisons.
   Once the tag test was cheap, a cached entry point per contract wrapper measured nothing more.
   Worth 1.04 to 1.08 times on top of #792 in Node (the tail loop: 1,845 to 1,749 ms) and 1.02 to 1.05 times in Chromium.

None of these changes the serialized form in `docs/lpm-format.md`: slots are computed when a program is loaded, and names stay in it.
