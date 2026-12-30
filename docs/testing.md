# Scamper Testing

## Structure

The test suite is rooted at `test/`, and its structure mirrors `src/`.
Paths in the tree below are relative to `test/`.

+ `scheme/` — the front end and compiler
    - `parsing/` — source to AST, via the generated Lezer parser
        - `core.test.ts` — parsing of each language feature
        - `corpus.test.ts` — parsing of realistic, multi-statement programs
        - `errors.test.ts` — error recovery and reporting on malformed input
        - `partial-programs.test.ts` (#804) — what is kept of a program that does not parse, and that no damage to one makes a pass over its AST throw
        - `grammar-keyword-parity.test.ts` — every reserved word has a matching grammar keyword production, and the reverse
        - `generated-parser-freshness.test.ts` — the generated parser matches `src/scheme/syntax.grammar`
        - `test-utils.ts` — shared parsing helpers
    - `repair.test.ts` (#804) — balancing the brackets of a program that does not parse
    - `literals.test.ts` — literal tokens: numbers, strings, chars, identifiers
    - `ast.test.ts` — AST helpers such as `expToString`
    - `ast-tree.test.ts` — the syntax tree panel's model: each node's label, name, and range, and the prose description
    - `sugar.test.ts` — re-sugaring raised expressions back to the derived forms they came from
    - `expansion.test.ts` — expansion of each sugared form at the AST level
    - `scope.test.ts` — scope-checking behavior; scope checking is an optional pass, run by the editor's diagnostics and the CLI's `--check`
    - `codegen.test.ts` — codegen of each language feature to LPM ops
    - `recorder.test.ts` — recording every value an expression takes, for the Values panel
    - `raise.test.ts` — raising a running fiber's LPM state back to the AST
    - `tracing.test.ts` — execution tracing
    - `index.test.ts` — the front-end pipeline end to end: tokenize, parse, compile
    - `docstring/` — docstring comment parsing and doc tags
+ `lpm/` — the back end and runtime
    - `ops.test.ts` — each opcode in isolation
    - `machine.test.ts` — combinations of opcodes
    - `range.test.ts` — the range datatype, as plain data
    - `serialize.test.ts` — the serialized form of a program (#489): every form and literal kind round-trips, malformed input is refused, and one program's text is pinned
    - `scheduler.test.ts` — the scheduler
    - `util.test.ts` — LPM utility functions
    - `lang.test.ts` — core LPM constructs: values, modules, environments
    - `fiber.test.ts` — fiber execution
    - `renderer-categories.test.ts` (#779) — which renderer a category picks, in each of the places values are shown, and what `text` leaves alone
    - `native-contract.test.ts` — the native contract check (#734): arity, optionals, rest, `or/p`, `list-of`
    - `debug-renderers.test.ts` (#779) — what the `debug` category draws as boxes and pointers, in the IDE and in a page
    - `draw.test.ts` — the box-and-pointer drawings: each box's id and label, the arrow keys that walk them, and the environment drawing's Ctrl+J/Ctrl+U jumps
+ `libs/` — one `.test.ts` per module of `src/js/`
    - `prelude`, `rex`, `data`, `runtime`, `test`, `scene`, `image`, `lab`, and `html` have real coverage
    - `audio.test.ts`, `music.test.ts`, and most of `reactive.test.ts` are `test.todo` stubs, pending a browser-API mocking strategy
    - `scene.test.ts`, `image.test.ts` and `reactive.test.ts` each have a `.browser.test.ts` sibling for functions that need a real browser; see [Browser-mode tests](#browser-mode-tests)
    - `renderer.test.ts` (#779) — the renderers a program sets: which one is used, in each place values are shown, where they come from, and what happens when one fails or never ends
    - `image-libraries.test.ts` (#845) — `image` provides all of `color`, `drawing` and `scene`, and the documentation lists what `image` includes under its own library
    - `generated-sources-freshness.test.ts` — the generated library sources match `src/lib/*.scm`
    - `precompiled-libs.test.ts` (#489) — every library survives the serialized form, and the text of the generated `programs.ts` reads back as every library, in order, as `compileLibrary` writes it
    - `docstring-arity.test.ts` — every documented binding's signature declares the arity its implementation actually has, since contract insertion makes the docstring the runtime arity (#496)
    - `contracts.test.ts` (#495) — applies every contracted binding once *from Scheme*, since a contract wrapper is built only on that path: a test calling the native directly never runs it, and a library-internal call unwraps it (#476/#488).
      Arguments come from each binding's own docstring (`contract-samples.ts`), and `library-bindings.ts` is the shared walk over the library's documented definitions.
      Its `SKIP` list is what is still uncovered: the six contracts the suite cannot reach at all, each with the reason.
      Measured by recording every closure carrying `contractTarget` that `applyFn` enters, which is exactly "a contract ran": 54 of the 421 distinct contracted names (12.8%) were never entered before this test, 6 (1.4%) after.
    - `contract-parity.test.ts` (#734) — every contracted binding called through its native check and through its Scheme wrapper, with a stub in place of its implementation, giving the same values and errors; it also pins which bindings are checked natively
+ `apps/` — end-to-end tests for the applications
    - `web/` — the IDE end to end; `ide-server-files.test.ts` and `live-files.test.ts` (#902) have the server's own code at the other end of a real socket (`stubs/live-server.ts`); `embed-widget.test.ts` covers the reading widget (#375): several programs on one page, chained environments, and each widget's callbacks staying its own
    - `cli/` — the command-line runner against fixture programs
    - `files/` — the browser-storage rescue page (#130): its OPFS layer, its pure formatting helpers, and the page itself over a fake root
    - `docs/` and `search/` are not yet covered
+ `fs/` — the file-system layer
    - `opfs.test.ts`, `node-fs.test.ts`, `server-fs.test.ts` — each backend against the shared `FS` contract, including the text/bytes split (#385)
    - `file-kind.test.ts` — the extension table deciding how a file is read and edited
    - `backends.test.ts` — the fs/history pairing invariant
    - `config.test.ts` — how a deployment names its server
+ `history/` — a file's save history (#42), one file per backing
+ `theme/` — whether the page is in dark mode (#781)
+ `server/` — the file server: its route layer, accounts, and the MariaDB stores
+ `samples/` — runs the samples in `samples/` (#405) and requires that they report no errors.
  `scm-samples.test.ts` covers `samples/showcase.scm`, `samples/libs.scm` and the programs in `samples/projects/`; `reading-page.test.ts` covers `samples/reading.html`.
  Nothing else in the suite would notice a sample going stale, since samples are not compiled, imported, or linted.
  The split into two files is required: `runProgram` gives each program its own `Scheduler`, while a page runs on the Scamper singleton's.
+ `regressions/` — regression tests for fixed issues

## Browser-mode tests

A `*.browser.test.ts` file runs under real headless Chromium via Vitest's browser mode and Playwright (`test/vitest.browser.config.ts`).
This is needed by six features utilized by Scamper:

+ A real Canvas2D and font-metrics implementation — `test/libs/scene.browser.test.ts`, `test/libs/image.browser.test.ts` and `test/libs/tree.browser.test.ts`, for pixel rendering, `getImageData` round-trips, and `measureText`.
+ Real layout, for a component's geometry.
+ Real animation-frame timing against the real scheduler — `test/regressions/reactive-scene-flicker.browser.test.ts`, which samples what a frame actually puts on screen.
  A mock cannot say when a spawned fiber runs relative to a composite, which is what #724 turned on.
+ Real OPFS — `test/fs/opfs.browser.test.ts`, and the #429 regression, which removes `createWritable` to exercise the fallback worker a Safari user gets.
  `test/apps/files/files.browser.test.ts` is the other half of that: it pins that the rescue page shows the `.crswap` file the IDE hides, which only Chromium produces.
+ Native dialogs — `test/regressions/modal-reopen.browser.test.ts`, since jsdom has neither `showModal()` nor `close()`, and only a real key press closes a dialog with Esc.
+ The top layer, which jsdom does not have either — `test/apps/web/defined-name.browser.test.ts` (#874), for the pop-up on a name in a trace, which no pane may cut off.

Operational notes:

+ These files run one at a time (`fileParallelism: false`).
  One browser means one origin and therefore one shared OPFS, so a file that clears storage would empty another's fixtures mid-run.
+ They are excluded from `npm test` and `npm run validate` (see `test.exclude` in `vite.config.ts`), because a missing Playwright browser binary fails browser-mode startup outright.
  CI runs them as their own job.
  They *are* typechecked by `npm run typecheck:test`, which covers the whole of `test/`, so a browser spec that has drifted from `src/` still fails `npm run validate` even though nothing runs it there.
+ One-time setup: `npm run playwright:install` downloads a headless Chromium binary, cached outside the repository.
  Then run `npm run test:browser` or `npm run coverage:browser`.
+ On a bare Linux box that binary needs system libraries that are not installed alongside it.
  The symptom is a startup failure naming a missing shared object, such as `error while loading shared libraries: libatk-1.0.so.0`.
  Install them once with `npx playwright install --with-deps chromium`, which requires root and is what CI's `browser-tests` job runs.

## Tests of the whole stack

The tests in `test/e2e/` need a whole Scamper: the test server (see [A test server](server.md#a-test-server)).

```console
scripts/server/test-server
npm run test:e2e
SCAMPER_BROWSERS=chromium npm run test:e2e -- sharing    # one file, in one browser
```

They run in Chromium, Firefox and WebKit, over HTTPS, and are what CI's `server-smoke` job does.
**The server has a copy of the code**, so start it anew after a change to `src/` or `server/`.
Also do so after stopping a run half way, which can leave it without its API or with another database.

| File in `test/e2e/` | What it has |
| --- | --- |
| `live` (#902) | a student at two computers, who types into one file on both |
| `cut-off` (#902) | the same, while the network lets no WebSocket through |
| `storage` | where files are: on the server, in the browser, or only in the page, and on a site without a server |
| `projects` (#903) | an account with several projects |
| `sharing` (#903) | two people who have a project together |
| `labs` (#904) | an instructor, and two students who work on their lab |
| `account` (#920) | someone who changes their name and password, while they have a file open elsewhere |
| `admin` (#920) | an administrator who adds someone, looks at their files, and deletes their account |
| `log` (#920) | what an administrator finds in the log after two people shared a project |
| `policy` | a program that tries to run JavaScript, which the policy in the `Caddyfile` keeps it from |
| `missing-code` | each page while a part of its code does not arrive |
| `api` | what the server answers whatever the browser, so it runs once and needs none |
| `alone/server-killed` (#902) | the server is killed while a student types |
| `alone/notice` (#920) | the notice for everyone |
| `alone/database` (#920) | an administrator who downloads the database |
| `alone/scripts` | the scripts of `scripts/server/`: checks, dumps, restores, and upgrades of the database |

+ **Four files run at once**, and each has four of the sixteen students to itself: `student(1)` to `student(4)`.
  Before each file, `setup.ts` deletes what earlier ones have left in their accounts.
  `instructor` and `admin` are the same for all, so a test looks only at what it made itself there, and deletes it.
+ **Those in `alone/` run one at a time after the others**, since they stop the server, replace the database, or need everyone else to be gone.
+ `scamper.ts` has what tests do with pages, and `server.ts` what they do without: the API, accounts and scripts.
+ They only ever run against the test server.
  Its passwords are public, and the tests replace its database, which they put back.
+ The tests need Docker themselves, to run scripts and to stop the server.

## A class at once

`npm run load:lab` tells how a server does with a whole class (#904).
Pairs of students start one lab at the same moment and all type, while an instructor watches them.
It is no test, and CI does not run it: it prints how long things took, for a person to judge.
Thirty pairs, who type two keys a second each for five minutes:

```console
scripts/server/test-server
npm run load:lab -- 30 2 5
```

It says where to watch them, as `instructor@example.edu`.
For another server, name it and one account there that both administers it and runs labs:

```console
SCAMPER_URL=https://scamper.example.edu SCAMPER_EMAIL=... SCAMPER_PASSWORD=... npm run load:lab -- 30 2 5
```

+ It makes the students, `load-1@example.edu` and so on, and deletes them afterwards with their projects and the lab.
  If it is stopped half way, the next run tidies up.
+ A server takes at most 100 sign-ins at once from one address, so that is enough for 49 pairs.
+ A key should be in the database within about three seconds, since a file is stored at most every two, and all keys have to arrive.
+ `docker stats` shows meanwhile what the server and the database take.
  On a desktop computer in December 2026 that was 10% of one core and 115 MB for the server, and 5% and 170 MB for the database.

## Style

+ Use the harnesses rather than setting up an execution environment per test.
+ Run programs through `runProgram` (`test/harness.ts`), never a hand-written `while (!fiber.isDone()) fiber.step()` loop.
  `runProgram` drives a real `Scheduler`, which is the only thing that services blocking primitives (`with-file`, the `file` library, `with-image-from-url`) and file imports, so tests exercise the same path as the IDE and CLI.
  Variants: `runProgramValues` for values rather than rendered text, `runProgramTraced` and `reductionTrace` for reduction traces, and `runProgramWithHTML`.
+ Step a fiber directly only in LPM-level tests: those covering the fiber/VM contract itself (`test/lpm/fiber.test.ts`, `machine.test.ts`, `ops.test.ts`), or those that must observe the machine *between* steps, such as frame depth and per-step raise or sugar.
  Use `stepFiberToCompletion` or `stepFiberWith` (`test/util.ts`) to make the intent explicit.
  Neither handles blocking primitives, file imports, or error recovery.
+ Library and language-feature tests cover standard cases, corner cases where the function's contract makes them meaningful, and failure cases.
+ Keep test descriptions short rather than full sentences.
