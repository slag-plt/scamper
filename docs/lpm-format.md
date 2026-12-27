# The serialized form of an LPM program

Format version: 1

A compiled Scamper program written down as JSON (#489).
The production build uses it to ship the standard library precompiled, so a page load runs the libraries without compiling them.

What a program *is* is described in `docs/language.md`, "The runtime": a tree of blocks of ops, each run as a zipper by a frame.
This document says only how one is written.
The reader and writer are `serializeProg` and `deserializeProg` in `src/lpm/serialize.ts`.

## The document

~~~json
{"lpm": 1, "prog": [stmt, ...]}
~~~

`lpm` is the format version, and `prog` is the program's statements in order.

## Rules

Each op, statement and pattern is one JSON object, with `tag` and the field names of its interface in `src/lpm/lang.ts`.
Five rules say how each field is written:

1. **Ranges** are six numbers, the arguments of `rangeOf`: `[beginLine, beginCol, beginIdx, endLine, endCol, endIdx]`. `noRange` is `[-1, -1, -1, -1, -1, -1]`.
2. **A field whose value is undefined is left out.** These are the optional fields: `provenance`, `restParam`, `name`, `alias` and `failMsg`.
3. **`idx` is never written.** The count of `let` and `match` is 0 in every compiled program, since a running one keeps its count in its frame, and reads back as 0. Writing one that is not 0, from a program that is running, is an internal error.
   Nor is what loading a program adds to it: `depth` and `index` on `var`, and `scopeNames` on `let` (see `src/lpm/resolve.ts`). The reader works them out again.
4. **A block** (`Blk`) is an array of ops.
5. **A literal value** (`value` on `lit` and `plit`) is written as its own representation. Only what JSON cannot hold is escaped:

   | Value | Written as |
   |---|---|
   | a finite number other than -0, a boolean, a string, `null` | itself |
   | a vector | an array, each element written by this rule |
   | a char, a struct, a pair, a list cell, a plain object | an object, each field written by this rule |
   | void | `{"##scamperTag##": "void"}` |
   | `Infinity`, `-Infinity`, `NaN`, `-0` | `{"##scamperTag##": "number", "value": "Infinity"}`, and so on |

   The fields `scamperTag` and `structKind`, which are symbols in memory, are written as `##scamperTag##` and `##structKind##`.
   A map with one of these keys cannot be written.

   A closure, a Javascript function or a host object cannot be written, and trying is an internal error. Nor can a `probe` op, which holds a Javascript function. None occurs in a compiled program.

## Ops

| `tag` | Fields |
|---|---|
| `lit` | `value`, `range`, `provenance` |
| `var` | `name`, `range` |
| `cls` | `params`, `restParam`, `name`, `body`, `range`, `provenance` |
| `ap` | `numArgs`, `range`, `provenance` |
| `ap-spread` | `range` |
| `let` | `bindings`, each `{pat, value, failMsg}` with `value` a block; `body`, `range`, `provenance` |
| `if` | `thenB`, `elseB`, `range`, `provenance` |
| `match` | `branches`, each `[pat, block]`; `range` |
| `hole` | `range` |
| `pop-scope` | `range` |
| `push-handler` | `range` |
| `pop-handler` | `range` |

## Statements

| `tag` | Fields |
|---|---|
| `define` | `name`, `expr`, `range` |
| `disp` | `expr`, `range` |
| `stmtexp` | `expr`, `range` |
| `import` | `name`, `kind` (`builtin` or `file`), `alias`, `range` |
| `export` | `names`, `range` |

## Patterns

| `tag` | Fields |
|---|---|
| `pwild` | `range` |
| `plit` | `value`, `range` |
| `pvar` | `name`, `range` |
| `pctor` | `name`, `args`, `range` |
| `pvec` | `args`, `range` |

## What is not stored

+ **Where a program is loaded from**: its code origin (`user`, `import` or `builtin`), its module name and its home environment. The loader supplies them, as it does for a program compiled on the spot.
+ **Anything a program builds when it runs**: closures, environments and modules. A precompiled library is therefore still run at startup, defining its bindings.
+ **Docstrings.** What they contribute to running a program, its contract checks and their messages, is already ops and literals in it. The editor and the docs page read docstrings from the library sources.

## Reading

The reader rebuilds every node through its `mk*` constructor in `src/lpm/util.ts`, then resolves the program's locals to slots (`resolveProg`), as codegen does for a program it has just built.
A wrong version, an unknown tag, a missing field or a malformed range is an internal error naming what it found.
It checks shape only: its input is our own build output.

## Versions

The version is `LPM_FORMAT_VERSION` in `src/lpm/serialize.ts`, and this document's first line.
Any change to an op, a field or an encoding raises it.
`test/lpm/serialize.test.ts` round-trips every form and pins one small program's text, and `test/regressions/lpm-format-doc.test.ts` checks the tags and the version here against the code.
Neither catches a field renamed in the writer and the reader alike, so raising the version is the author's to remember: anything that changes what the writer emits changes the format.

## Example

`(define f (lambda (x) x))`, with line breaks added:

~~~json
{"lpm": 1, "prog": [
  {"tag": "define", "name": "f", "expr": [
    {"tag": "cls", "params": ["x"], "name": "##anonymous##", "body": [
      {"tag": "var", "name": "x", "range": [1,23,22,1,23,22]}],
     "range": [1,11,10,1,24,23]}],
   "range": [1,1,0,1,25,24]}]}
~~~

## Where it is used

+ `npm run generate-lib-programs`, part of `npm run generate`, writes `src/lib/generated/programs.ts`: every library compiled and serialized, by `compileLibrary` in `src/lib/precompile.ts`.
+ A production build (`PRECOMPILED_STDLIB`, set by both Vite configs for a build) loads the libraries from that module.
+ The dev server, the tests and the CLI compile each library and serialize it on the spot instead, so nothing there can be stale and every run goes through the format.
