# Developing Scamper libraries

Scamper is divided into two parts:

+   A core Scheme runtime, the Little Pattern Machine, in `src/lpm/`.
+   A collection of libraries, most of them backed by Javascript, in `src/js/` and `src/lib/`.

The runtime interoperates with Javascript directly, so a library references an ordinary Typescript module directly via the `js-var` form.

## Interop-based libraries

In practice, most libraries interoperate with Javascript directly, so they are broken up into two parts.
For example, a library named `foo` is divided into two directories:

+   `src/js/foo/index.ts` exports plain Typescript functions and values.
+   `src/lib/foo.scm` binds each of them to a Scamper name with `js-var`, and carries the docstring the documentation page and the contract checker read.

`src/lib/test.scm` is a short example:

```scheme
;;; (test-result-ok desc) -> test-result?
;;;  desc : string?
;;; Returns a test result indicating that the test named `desc` passed.
;;; @category testing
(define-export test-result-ok (js-var "test_testResultOk"))
```

`js-var` looks a name up in a single map of every Javascript binding, built in `src/js/index.ts`.
That map is flat, so **every Javascript export is prefixed with its library's name** — `test_testResultOk`, `html_button`.
`src/js/image/` is the exception: it backs the `color`, `drawing` and `image` libraries, and exports `drawing_*`, `color_*`, `font_*`, and `image_*`.

## What a program may not reach

A program runs in the page of whoever opens it, and may be someone else's (see "Programs of other people" in `docs/server-architecture.md`).
With one of the page's own objects in hand, such as `window` or a function's `constructor`, it could do whatever that person can.
So a library keeps to three rules:

+   **`js-var` is for libraries only.** A program calls a Javascript function through its library's name, and so through the contract of its docstring.
    Give each one a docstring, and have it take nothing that it does not check.
+   **Never read a field whose name a program chose**, unless the object is a map (`L.isObj`) or a struct and the field is its own (`Object.hasOwn`).
    Write one with `L.setKey`.
+   **Do not hand out an object with the page's functions in it** as a map or a vector.
    An instance of a class, such as an HTML element, is fine: a program can pass it on, and cannot look into it.

`test/regressions/no-way-to-javascript.test.ts` has the ways that there were.

## Scamper-to-Javascript mapping

Plain Javascript types map onto Scamper types directly:

+   `(boolean? e) <=> typeof e === 'boolean'`
+   `(number? e) <=> typeof e === 'number'`
+   `(string? e) <=> typeof e === 'string'`
+   `(null? e) <=> e === null`
+   `(void? e) <=> e === undefined`
+   `(vector? e) <=> Array.isArray(e)`

Everything else is an object carrying the two fields named by `L.scamperTag` and, for structs, `L.structKind`: symbols from `src/lpm/lang.ts`.

```typescript
import * as L from '../../lpm'

export interface Ok extends L.Struct {
  [L.structKind]: 'test-result-ok'
  desc: string
}

export function test_testResultOk(desc: string): Ok {
  return { [L.scamperTag]: 'struct', [L.structKind]: 'test-result-ok', desc }
}
```

Pairs and lists are structs of kind `'pair'` and `'cons'`; a list is `null` or a `Cons`.
Add the kind of a new struct to `src/lib/structs.ts`, or the editor warns that a pattern with its name never matches; `test/libs/library-structs.test.ts` fails if one is missing.
Functions are either a `Closure` (a Scamper function, compiled to opcodes) or a `JsFunction`.
Any other object is a valid Scamper value, passed opaquely and operated on through the library's own API.

## Runtime support

Import these from `src/lpm/`:

+   `lang.ts` defines `Value` and the tagged-object shapes, and `util.ts` provides the query and construction helpers (`isStructKind`, `mkPair`, `nameFn`); `src/lpm/index.ts` re-exports both.
+   `error.ts` defines `ScamperError`, the exception library code should throw, and `ICE` for conditions that indicate a bug in Scamper itself.
+   `renderers/message.ts` exports `MessageRenderer`, which writes a value inside an error message, e.g., `` `no value for key ${MessageRenderer.render(key)}` ``.

To draw something differently in dark mode, use `src/theme/index.ts`: `isDarkMode()` says whether the page is dark right now, `readColorToken` resolves a color from `theme.css`, and `onThemeChange` says when to redraw.

Javascript code cannot call back into Scamper.
A procedure that needs to apply a caller-supplied function belongs in the `.scm` half instead, written against `with-handler` and the other special forms, e.g., `test-case` and `test-exn`.

A library function is one step of a student's reduction trace, and that holds for the whole call: a closure the library builds is library code too (it takes the origin of the frame that built it), and a tail call hands the shield to the frame that replaces it, so a callback never surfaces on its own.
Nothing has to arrange this by hand, but it is the property `Frame.hidden`, `Fiber.replaceFrame`, and `src/scheme/trace.ts` exist to preserve (#478).

### Showing the steps of a library function

A function whose steps a student should see, as with `map`, can **unfold** instead (#434).
In a traced run, the machine replaces the call with an expression equal to it, and the trace goes on from there:

```
    (map sqrt (list 4 9))
--> (list (sqrt 4) (sqrt 9))
--> (list 2 (sqrt 9))
--> (list 2 3)
```

The expression comes from a rule in `src/scheme/unfold.ts`, a function from the call's arguments to a new expression:

```typescript
// (fold f v (list x xs ...)) ~> (fold f (f v x) (list xs ...))
fold: ({ again }, f: L.Value, v: L.Value, l: L.List) =>
  l === null ? lit(v) : again(lit(f), call(f, v, l.head), lit(l.tail)),
```

+   The arguments are values that have passed the function's contract, so a rule declares the types that the docstring promises.
+   The expression really runs, in place of the function.
    It must give the same value, from the same calls in the same order.
    `test/scheme/unfold.test.ts` checks that; add the new rule's calls to its lists.
+   `again` calls the same function, whose rule then applies to what is left.
    `lib` calls another library function.
+   Return undefined to leave a call as one step, as for one that is about to fail: the function then reports its own error.
+   Wrap part of the expression in `quietly` to work it out within the same step.
    `|>` does so for each stage, so a trace of it shows only the values that pass from one to the next.
+   A function that walks a list goes in `walks`, which leaves a list of more than 100 elements as one step.

Only a call that the trace shows unfolds, so nothing changes inside library code or in an ordinary run.

## Renderers

A library that wants its values drawn, and not written as code, registers a renderer for them in `src/js/foo/renderers/`.
There is one `Renderer` for each place that values are shown: `vue.ts` for the IDE, `html.ts` for a reading, and `text.ts` for the command line and anywhere else that only takes text.

```typescript
HtmlRenderer.registerCustomRenderer(isFoo, (v, render, options) => ...)
```

`render` draws a value inside `v`; `options` are for one that is shown later, such as what a callback returns.

Whoever runs a program chooses a **category** of renderers: from the View menu in the IDE, with `--renderer` on the command line, or with `data-renderer` in a reading (#779).

+   `default` shows a value as itself.
+   `debug` shows what a value is made of: lists, pairs, vectors and structs as boxes and pointers.
    A struct with a `default` renderer keeps that one, so a library that has one only registers for `debug` as well if it has more to show.
+   `text` shows words and code alone.

Name the categories a renderer is for at the end of the call; with none, it is for `default`.
A value that a category has no renderer for is shown as in `default`, except that in `text` a value with a `default` renderer is written as its code.
So register for `'default', 'text'` when a value must not turn into code, as a file chooser must not, or when its renderer only writes words.

A program sets renderers of its own with `set-renderer!`, from the `renderer` library, and so can a library written in Scheme.
`src/lib/tree.scm` draws the picture of a tree that way.

+   They are part of the program's top level, as its definitions are (`Env.renderers` in `src/lpm/lang.ts`), and importing a library or file brings its renderers along.
    The newest is tried first.
    One set by the procedure of a button or a timer is only for that call.
+   Each value that is printed goes to its channel with the renderers there were at that moment (`src/lpm/program-renderers.ts`).
    The `Renderer`s ask those first, about the value and about each one inside it.
+   What one returns is shown in place of the value: a string as words, and anything else as itself.
    In `text`, a value for which there is only a `default` one that returns neither a string nor an error is written as its code.
+   Drawing cannot wait, so a renderer runs to its end at once.
    One that takes longer than a second over a value is not used again in that run.
+   In one drawing of a printed value, renderers are used at most 10,000 times, for two seconds, and 100 deep; the rest of what is inside it is shown as usual.
+   What a renderer gives is kept with the printed value, so scrolling back to it does not start its animation again.
+   The IDE draws a copy of a value that can change, so test for one with `equal?` and not `eq?`.
+   The Environment panel and the steps of a trace do not use a program's renderers.

## Argument checking

Arity and argument types are not checked by Javascript, and are not checked by hand.
`src/lib/index.ts` compiles each library with `insertContracts: true`, which derives a contract from the docstring above each `define-export` and wraps the export in it.
The signature line and the `param : predicate?` lines are therefore load-bearing.
A docstring attaches to the definition *directly* beneath it, so a helper written between a docstring and the function it documents would take that function's contract.
The signature's name is checked against the name being defined, so getting this wrong fails the library load rather than contracting the wrong function (#479).

The docstring's arity is therefore the binding's *runtime* arity: the wrapper takes exactly the parameters the signature declares, and Javascript checks none of it, so a missing argument reaches the implementation as `undefined` and an extra one is dropped.
`test/libs/docstring-arity.test.ts` sweeps every documented binding and fails when a signature can hand its implementation too few or too many arguments, when a function's signature names something that is not callable, or when a constant's signature names a function (#496).
It compares arity only; predicates are not checked against the implementation.

A call is checked natively when every predicate in the signature is a native, or `or/p` or `list-of` over natives (#734).
The wrapper's Scheme body then runs only for a call that fails, to report it, so a contract costs a few Javascript calls rather than an interpreted wrapper.
Any other predicate silently uses the wrapper on every call, which is correct but slow; `test/libs/contract-parity.test.ts` names each binding that does.
A parameter must not share a name with a predicate in its own signature, or the native check is skipped.

A predicate is looked up in the library whose signature names it, so a library binds every predicate its parameters use, even one that belongs to another library.
`src/lib/drawing.scm` binds `color?` with a plain `define`, which keeps it private; `src/lib/reactive.scm` exports its copy of `button?`, since programs that import only `reactive` use it.
A name that two libraries export must be the same native in both, or importing both is reported as a collision (#682).

## A library that includes others

`(import image)` also provides everything in `color`, `drawing` and `scene` (#845).
Rather than list every one of those names in an `export`, `libraryIncludes` in `src/lib/index.ts` lists the libraries that each library includes, and the loader merges them.
The included names are in scope in the library's own definitions and signatures, so `src/lib/image.scm` binds no predicates of its own for them.
The documentation page lists each procedure under the library that defines it, not under the one that includes it.

## Wiring a new library

1.  Write `src/js/foo/index.ts`, prefixing every export with `foo_`.
2.  Add it to the imports and to the `internals` map in `src/js/index.ts`.
3.  Write `src/lib/foo.scm`, binding each export with `js-var` under a docstring.
4.  If the library ships custom renderers in `src/js/foo/renderers/`, add an entry to `src/app/web/renderers.ts` as well.
    That file and the `internals` map are two independent enumerations of the same set of libraries, so a library missing from it silently renders as plain text in the browser.

The `.scm` file needs no registration.
`scripts/generate-lib-sources.mjs` reads every `*.scm` in `src/lib/` into `src/lib/generated/sources.ts`, and `src/lib/index.ts` runs each one at startup, recording the result in the registry in `src/lpm/builtin-registry.ts` that `import` consults.
In development, tests and the CLI it compiles each library first; a production build loads them precompiled, from `src/lib/generated/programs.ts`, which `npm run generate` writes (see `docs/lpm-format.md`).

A library needs no Javascript at all if it does not want any: `src/lib/gradescope.scm` is plain Scamper and has no `src/js/gradescope/index.ts` entry in `internals`.
`src/lib/tree.scm` needs it only for the picture of a tree, and shows how to use `struct` in a library: its procedures get their docstrings, and so their contracts, by being defined again.
`src/lib/scene.scm` does the same, and leaves only what Scheme cannot do, such as painting a scene, to `src/js/scene/`.
