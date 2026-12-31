# CLAUDE.md

This file provides guidance to LLM agents when working with code in this repository.

## Project Overview

**Scamper** is a mini-Scheme implementation designed for teaching multimedia programming on the web. It provides a complete web-based programming environment with IDE, documentation viewer, command-line runner, and an embeddable widget.

## Tech Stack
+ Host language: Typescript
+ Scripting languages: Python (large scripts) and Bash (simple scripts)
+ Package manager: Node
+ Build system: Vite
+ Build system and package manager: Node
+ Source language: R7RS Small Scheme with extensions drawn from Racket and Clojure
+ UI frameworks: Vue and Codemirror (text editor)
+ Scamper support libraries
    - Lezer (parsing)
    - Chart.js (data charts)
    - Papaparse (CSV parsing)
    - Webaudiofont (web audio management)
+ Linting: ESLint

## Development Commands

Scamper has three different entry points, differing only in where a user's files live.
The IDE decides at startup by fetching `/config.json`—absent means browser storage, present means the server it names—so one build serves all three.

1.  **Static** (`npm run dev`, `npm run build`): front end alone, files in OPFS.
    No server.
    Most work needs only this.
2.  **In-memory** (`npm run dev:memory`): both halves wired together, back end holding everything in memory with no accounts.
    For work on the API, `src/fs/`, or history without Docker.
3.  **Full stack** (`scripts/server/server-up`): MariaDB + the API + Caddy serving the built front end and proxying `/api` to it, all one origin.
    The real deployment; its interface is the bash scripts, which are the *administrator's* tools rather than build steps.

### Building

+ `npm install`: installs dependencies
+ `npm run generate`: writes the generated files, all gitignored: the Lezer parser, `src/lib/generated/sources.ts`, and `src/lib/generated/programs.ts`, the standard library precompiled for a production build. Install, `dev`, `build`, `typecheck` and `cli` run it first
+ `npm run dev`: arrangement 1—front end only, files in the browser
+ `npm run dev:memory`: arrangement 2—front end *and* the `server/` back end, wired together. The back end runs in memory with no sign-in unless `DATABASE_URL` is set (`SCAMPER_SERVER_PORT` moves it off 3000)
+ `npm run dev:server`: starts the `server/` back end alone, watching for changes (`PORT` overrides its port)
+ `npm run build`: full production build (compilation + bundling) into `dist/`, via `scripts/build`. Two Vite builds: the site, and then `dist/scamper-embed-<version>.js`—the reading widget as a single self-contained file (`vite.config.embed.ts`), which is what a reading on another site includes. A `scamper-embed.js` beside it imports that one, keeping the unversioned URL a deployment served before (#704). See `docs/embedding.md`
+ `npm run preview`: serves the built `dist/` locally, i.e. arrangement 1 as deployed
+ `npm run clean`: cleans the build
+ `npm run deploy`: deploys the *front end* to the production server (requires Unix and `compsci` host)

**A server on a different origin from the front end is not supported**, deliberately: it would mean CORS, `SameSite=None` cookies, and exposure to browsers restricting third-party cookies.

### The file server

+ `scripts/server/server-up [--build]`: runs the whole app via `docker compose` — MariaDB, the API, and Caddy serving the built front end while proxying `/api` — applying migrations first, then waits until it answers. This is also how it is deployed; there is no deploy script for it. Needs a `.env` (see `.env.example`). `--build` is required after any change to `server/` *or* the front end, since the images hold copies of both. Flags pass through to `compose up`, which is what a deployment uses: `--pull always --no-build` runs the images CI published instead of building on the host
+ `scripts/server/server-sync`: the same thing under cron — pulls the repository and the images, and deploys only when they are not what it last deployed, so a release reaches the server on its own. Silent when there is nothing to do; a pinned `SCAMPER_TAG` turns it off and is also the rollback
+ `scripts/server/test-server [--address <address> | --down]`: a complete server to try things on (#973), at https://localhost:9443, with the students `user1` to `user16`, `instructor` and `admin`, each `@example.edu` with its name as the password, and each with a few projects from `samples/`. It **always starts anew**, its database included, from the code of the checkout. It is a stack of its own, beside any other. `SCAMPER_STACK=test` before another script has that work on it: `SCAMPER_STACK=test scripts/server/server-up --build` tries a change and keeps the database. See `docs/server.md`
+ `scripts/server/web-update`: rebuilds and swaps *only* the front-end container, leaving the API and database running. Use this for a front-end patch on a machine that can build; a host that pulls does `docker compose pull web && docker compose up -d --no-deps web` instead. `server-up --build` recreates everything, migrations included
+ `scripts/server/server-down [--wipe]`: stops it. The database survives; `--wipe` destroys it, after a typed confirmation
+ `scripts/server/server-dump [--keep <label> | --nightly | <file>]`: dumps the whole database, by default to `dumps/scamper-<timestamp>.sql.gz`, and notes that in the log
+ `scripts/server/server-restore <dump>`: replaces the whole database with a dump, after dumping what is there. If it fails halfway, nothing starts the server until it is put right
+ `scripts/server/db-migrate`: runs the migrations alone, as `server-up` does before it touches the site. It compares the version of the database's tables with the one the images need (`-- Version` in `server/schema.sql`): it refuses to go back, and upgrades an older one with the server stopped, a dump from before and checksums (#903). See "Changing the tables" in `docs/server.md` before changing one
+ `scripts/server/db-census`: counts what is in the database, and changes nothing
+ `scripts/server/db-checks`: prints checksums of every file and version, to compare before and after a migration, and changes nothing
+ `scripts/server/doc-check`: checks every file against its live document (#902), and changes nothing
+ `scripts/server/live-check <address> <email>`: tells whether WebSockets reach the server through its public address, by holding one open for ten minutes
+ `scripts/server/user-{add,list,info,rename,chemail,chpwd,instructor,admin,delete}`: account management, each running `server/src/admin.ts` inside the container. `user-admin` says who may administer the server, on the page at `/admin` (#920). There is no sign-up: accounts are made with `user-add` or on that page, and administrators only with `user-admin`. `BETTER_AUTH_URL` in `.env` must match the origin the browser is on, port included, or sign-in fails with `Invalid origin`
+ `npm run db:migrate --workspace @scamper/server`: creates BetterAuth's tables. Only needed when running the server *without* Docker — compose does it
+ `npm run account -- <command>`: the same account commands, for a database reachable from the host (i.e. no Docker). Against the compose stack its port is deliberately unpublished, so use the scripts above
+ `npm run start:server`: runs the back end without watching, as the container does
+ CI (`.github/workflows/node.js.yml`) builds `scamper-{web,server,migrate}` and pushes them to ghcr.io from every green main, tagged `latest` and by commit; a commit that changes `package.json`'s version is also tagged with it and moves `release`. `SCAMPER_TAG` in `.env` chooses which a host follows — `release` (the default) deploys on version bumps only, `latest` on every merge, a version pins. Compose still builds any service whose tag is missing locally, so development is unaffected
+ `SCAMPER_TRUSTED_ORIGINS` in `.env`: further origins that Scamper is used at, comma-separated; at any other, nobody can sign in or change anything (#985). Locally it lets `npm run dev -- --mode server` on :5173 use the compose stack without editing `BETTER_AUTH_URL`

### Validation

+ `npm run validate`: runs the full validation process (test, typecheck, lint)
+ `npm run test`: runs the full test suite
+ `npm run typecheck`: runs the typechecker 
+ `npm run typecheck:server`: runs the typechecker over the `server/` workspace
+ `npm run typecheck:test`: runs the typechecker over `test/`, under the same `strict` settings as `src/`. Blocking in `npm run validate` since #509, so a fixture that has drifted from the interface it is testing fails the build -- including one in a browser spec, which nothing else in `validate` runs. Run it alone only after `npm run generate`, which `validate` has already done by this point
+ `npm run test:e2e`: the whole of Scamper in Chromium, Firefox and WebKit, its API, and the scripts that dump, restore, check and upgrade the database, on the test server, which has to be running and holds a copy of the code (`scripts/server/test-server` starts it anew). `SCAMPER_BROWSERS=chromium` for one browser. It is the `server-smoke` job, and not part of `validate`; see `docs/testing.md`
+ `npm run load:lab`: a whole class that types in one lab, to see how a server does with it, by default the test server. Run by hand; see `docs/testing.md`
+ `npm run lint`: runs the linter. **It fails on a single warning** (`--max-warnings 0`): every rule here is a warning by design, since `eslint-plugin-only-warn` is what the config loads, so this is what makes any of them binding. A warning that is genuinely wanted -- a guard the types cannot see, a deliberate `any` at a boundary -- is disabled on the line with the reason beside it, never left to accumulate
+ `npm run lint:fix`: automatically fixes simple linter errors
+ **`npm run validate` must be clean before a pull request is *opened*.** CI runs exactly it (`npm ci && npm run validate`), and `build (22.x)` is a required check, so a pull request opened red cannot merge. Pushing a branch is free -- the workflow triggers only on a pull request and on main, so a branch with no pull request runs no CI at all. Open one when the work is ready, not to store it
+ `npm run validate` does not start a server. The compose stack -- migrations, account creation, sign-in, saving a file -- is covered only by `npm run test:e2e`, which is the `server-smoke` job in CI and the one thing that exercises `auth migrate`. A change to `server/`, `docker-compose.yml`, or the BetterAuth dependency is not verified until that job is green
+ Dependabot alerts: check `.dependency.scope` before anything else. `development` ones do not run while the server answers requests. See `docs/dependencies.md` before silencing one, or upgrading `better-auth`

### Releases

+ **No class uses the server until the next one starts** (as of 2026-12-27), so a deployment disrupts nobody: plan no quiet hours, gradual rollouts or staff trials. Only the last class's files have to be preserved. What is left to do before the next class is in `docs/deployment-plan.md`
+ A release is a commit on main that changes `version` in `package.json`; that is what deploys to a server and what decides the patch notes a student is shown. Ordinary merges deploy nowhere. See `docs/releasing.md`
+ Cut one with `npm version <patch|minor|major> --workspaces --include-workspace-root --no-git-tag-version`, which writes `package.json`, `server/package.json`, and `package-lock.json`. The `version` job checks that they agree, that the version rose, and that a minor or major release has an entry in `patch-notes.md`
+ A release is previewed before it lands. The release pull request carries a release-candidate version (`4.4.0-rc.1`), and the `preview` job publishes a client-side-only build of it to GitHub Pages at `slag-plt.github.io/scamper/<version>/`, commenting the URL. `version` deliberately fails while the version carries an `-rc` suffix, so dropping it is what makes the pull request mergeable and a candidate never reaches main
+ Every push to main publishes the same kind of build to `slag-plt.github.io/scamper/main/`, for trying what has merged but not been released

### Patch notes

**Every pull request that changes user-facing functionality adds exactly one
line to the patch notes** in `patch-notes.md` at the repository root, under the
`# next` heading at the top. Notes are written as the work lands rather than
gathered at release time, and `# next` is where they accumulate, so no pull
request has to decide which release it belongs to.

+ Work a student cannot see adds no line -- a refactor, a test, a CI or tooling change, contributor documentation. Say so in the pull request instead, so the omission reads as a decision rather than an oversight
+ One line per PR, and one sentence per line. It summarises the change; it is not a changelog of the commits in it
+ Write it for a student, in terms of what they will notice, not how it was built. `patch-notes.md` is what the IDE shows them on their first load of a new version
+ The format is the whole specification: `# <version>` starts an entry, `- <text>` is a note, `> <text>` under a heading is an optional headline, and everything else is ignored. `.gitattributes` merges this file with `merge=union`, so concurrent pull requests add their lines side by side instead of conflicting; a bullet is a whole line, so there is no punctuation two appends could collide over. Nothing may depend on the order of notes within an entry, since the merge decides it
+ **A note's text is not Markdown**, despite the file's name: `PatchNotesModal.vue` renders it with `{{ item }}`, so a code span or link would be shown to a student verbatim. Name procedures bare; `test/regressions/patch-notes-plain-text.test.ts` pins this
+ `src/app/web/patch-notes.ts` parses that file and is not where notes are edited
+ **Do not bump `package.json`, and do not rename `# next`.** Both belong to the release pull request, which renames it to the version it is cutting and leaves a fresh empty one behind; see `docs/releasing.md`. Nothing reaches a student before then, since `compareVersions` reads `next` as NaN and `patchNotesSince` never returns it

## Architecture Overview

### Source Tree Layout

+ `scripts/` — Standalone Node/bash scripts for parser generation, deployment, and build validation that live outside the Vite pipeline.
+ `public/` — Static assets (CSS, fonts, images, and the few scripts that a page runs before it is painted, since the policy in the `Caddyfile` allows none within a page) copied as-is into every build output.
+ `src/` — All application and language-implementation source code.
  - `src/app/` — The end-user apps, one folder each:
    - `src/app/admin/` — The pages of administrators (#920), at `admin.html`, which a server has at `/admin`: how the server is doing, its accounts, to add, change and delete them, and to look at someone's files or take them all, the log of what people did, and a copy of the database to download. Reachable by URL only.
    - `src/app/cli/` — Node-based command-line entry point for running Scamper programs outside the browser.
    - `src/app/docs/` — Vue app rendering the searchable API/library documentation site (`docs.html`).
    - `src/app/files/` — The browser-storage rescue page (#130), at `files.html`: it lists everything in OPFS, downloads it, and deletes it, so a student wedged by an oversized file need not clear the site's data. Reachable **by URL only** — nothing in the IDE links to it, deliberately. See `docs/browser-files.md`.
    - `src/app/labs/` — The page on which instructors run labs (#904), at `labs.html`: a table of theirs, and with `?lab=<id>` one of them with a live tile for each project that its students have started, which opens a preview of it. Students start from the lab's link, at `projects.html`.
    - `src/app/projects/` — The page with the list of a user's projects (#903), at `projects.html`: making, renaming, copying, archiving and deleting them. Below them, at `projects.html#account`, one changes one's name and password (#920). The IDE shows one project at a time, and links here. It borrows the dialogs, menus and sign-in of `src/app/web/`, and loads nothing of the language.
    - `src/app/search/` — Only `search.html`, a redirect. Search was its own app until #403 folded it into the docs page; the URL stays so older links keep working.
    - `src/app/shared/` — What the pages beside the IDE have in common: the header with who is signed in, keeping what they show up to date, doing things to a row of a table, and looking at files without editing them. `NoticeBar.vue` has the notice that administrators set for everyone (#920), also in the IDE and the documentation.
    - `src/app/web/` — Browser-facing UI: the IDE and its Vue components.
      - `src/app/web/embed/` — The transcript widget a reading embeds (#375): a `.scamper-transcript` block becomes its code interleaved with its output. See `docs/embedding.md`.
      - The file drawer's folders (#570) are only parts of the files' names: `folders.ts` finds them there, and `FolderContents.vue` draws them. See `docs/server-architecture.md`.
      - The Code Problems pane under the code lists what the compiler says about the open file, which is also what the editor marks: `code-problems.ts` holds what the last analysis found, `composables/use-code-problems.ts` decides when the pane opens by itself, and `CodeProblems.vue` draws it. The output shows only what happens while a program runs, and keeps the last working run until the code compiles.
      - The syntax tree panel is a snapshot of the open file's AST, retaken on Refresh: `src/scheme/ast-tree.ts` gives each node a label and a spoken name, and `AstWindow.vue` draws it as an outline a screen reader can walk with the arrow keys, with a prose description, or as a diagram. Ported from the 2025 viewer at commit 9bc46ae3.
      - The Values panel (#373) shows every value the highlighted expression took, one row per call: `src/scheme/query.ts` rewrites the program to report to the recorder in `recorder.ts`, `composables/use-values.ts` runs one of the function's `@example`s, and `ValuesWindow.vue` draws the table.
      - The Debug Console (#784) holds the text of each value passed to `probe`, a prelude function that returns its argument. It gets there by the run's `debug` output (`RunHandle` in `src/lpm/spawn.ts`), which the CLI sends to standard error and a reading to the browser's console.
      - The environment panel draws what the last run of the file to finish defined, each binding as its name pointing to its value: `src/lpm/renderers/draw.ts` draws values as boxes and pointers a screen reader can walk with the arrow keys, and `composables/use-environment.ts` keeps that run's top level. The same drawings are the `debug` category of renderers (#779). From the `draw` branch (summer 2026); experiments it left behind are listed at the top of `draw.ts`.
  - `src/fs/` — File system abstraction (browser OPFS, or only the page's memory where a browser keeps no files, Node on the CLI, the Scamper server when logged in) used to load and save Scamper source files. `src/fs/index.ts` pairs a file system with its history as one `Backend`, so the two can never be mismatched. Every file is in a project (#903): `projects.ts` says what one can do with those, in the browser or on the server, and `src/app/web/page-project.ts` which one a page shows.
  - `src/history/` — A file's save history (#42), as an interface with two backings: `flat-file.ts` keeps snapshots in a `.{filename}.history` blob beside the file, `server.ts` keeps one row per snapshot in the database. `policy.ts` decides when a save is worth recording and is shared with `server/`.
  - `src/live/` — A file's text as a shared Yjs document (#902), which is what the editor edits. `text.ts` holds what the browser and the server have to agree on, and `messages.ts` what they tell each other. An `OpenFile` (`open-file.ts`) saves it: as edits if it is on the server (`src/app/web/live-document.ts`), and as a whole if it is in the browser (`local-document.ts`). On the server, `server/src/documents.ts` owns the documents. See `docs/server-architecture.md`.
  - `src/js/` — The JavaScript "native" package: one folder per library that Scamper's standard library binds to via `js-var`.
  - `src/lib/` — The Scamper-language standard library (`.scm` sources) plus the loader that registers them at startup: compiled on the spot in development, tests and the CLI, precompiled by `npm run generate` for a production build (`docs/lpm-format.md`).
  - `src/lpm/` — The Little Pattern Machine, the runtime: fibers, scheduler, stack frames, and the handlers that execute compiled programs.
  - `src/scheme/` — The Scheme language front end: reader, AST, macro expansion, scope checking, and codegen down to LPM ops.
+ `gradescope/` — The Gradescope autograder harness (#404): `setup.sh`, `run_autograder`, and an example `autograder.scm` that an instructor zips and uploads. Not a build script; see `docs/gradescope.md`.
+ `server/` — The Scamper file server: an npm workspace with its own `package.json` and `tsconfig.json`, holding the back end that serves a user's files (issue #357). Kept in this repo rather than a separate one so the `FS` contract in `src/fs/fs.ts` has a single definition and both sides of a change land in one PR. ESLint enforces the boundary: `src/` may not import `server/src/`, and `server/` may import *types* from `src/` but *values* only from the three shared contracts, `src/fs/fs.ts`, `src/history/policy.ts` and `src/live/text.ts`. The server's DOM-free `tsconfig.json` backstops it, turning any stray browser import into a typecheck error.
+ `samples/` — Scamper in action (#405): `showcase.scm` for the language, `libs.scm` for the libraries, `reading.html` embedding two readings on one page, and `projects/` with what the accounts of the test server start with. Development artifacts rather than build inputs — nothing here ships — and `test/samples/` runs all of it so nothing goes stale.
+ `test/` — Vitest test suites

## Compilation Pipeline

`src/scamper.ts` and its singleton `Scamper` object is the entry point for all Scamper language services.

### Front-end

1. **Parsing** (`src/scheme/syntax.grammar` and `lezer-bridge.ts`): handled by Lezer. A program that does not parse has its brackets balanced (`repair.ts`) and still yields an AST, which only the editor's services use: anything that runs or rewrites code goes through `tokenizeAndParse`, which returns no program after an error (#804). `malformed.ts` says which part of a form is missing or left over
2. **AST definitions** (`src/scheme/ast.ts`): an `Unknown` stands for source that does not parse
3. **Contract insertion** (`src/scheme/contract.ts`): wraps a library's documented functions in checks of their docstrings, on the AST before expansion
4. **AST expansion** (`src/scheme/expansion.ts`): rewrites the derived forms into the core
5. **Scope checking** (`src/scheme/scope.ts`): an optional pass over its own expanded copy, for the editor's diagnostics and the CLI's `--check`
6. **Code generation** (`src/scheme/codegen.ts`): lowers the core AST to LPM ops

### Back-end

The back-end of Scamper is the Little Pattern Machine (LPM), which runs each expression as a zipper: a frame's value stack holds what is already evaluated, its op list what is still to run. The machine manages
Scamper programs as a collection of fibers of execution. See `docs/language.md`.

1. **Op definitions** (`src/lpm/lang.ts`): LPM values, runtime structures, and the op language
2. **Loading** (`src/lpm/load.ts`): reads and runs every file a program imports, each once, before its first statement
3. **Fibers** (`src/lpm/fiber.ts`) and the **scheduler** (`src/lpm/scheduler.ts`) that runs them
4. **Op execution** (`src/lpm/handlers`)
5. **Output system** (`src/lpm/output`): definitions of output and error channels with implementations for text and web-based rendering
6. **Rendering system** (`src/lpm/renderers`): one renderer of LPM values for each place they are shown (Vue, HTML, text), in which each value can have several under different categories (`default`, `debug`, `text`), chosen by whoever runs the program; a program adds its own with `set-renderer!` (`src/lpm/program-renderers.ts`) (#779)
7. **Raising** (`src/scheme/raise.ts`, `sugar.ts`, `trace.ts`): turns a running frame back into source, for traces and step mode

### Apps

+ `src/app/web`: the main web IDE
+ `src/app/cli`: the command-line driver for console-based execution of Scamper programs
+ `src/app/projects`: the list of a user's projects, and their account, at `projects.html`
+ `src/app/labs`: the labs of an instructor, at `labs.html`
+ `src/app/admin`: the overview, accounts, log and database of a server, for its administrators, at `/admin`
+ `src/app/docs`: the standard library documentation pages 
+ `src/app/search`: a redirect to the docs page, which absorbed search in #403
+ `src/app/files`: the browser-storage rescue page, at `files.html` (e.g. `http://localhost:5173/files.html`). Not linked from anywhere in the UI — the URL is the only way in

## Design Notes

+ Scamper is maintained by undergraduate research students, so favor simpler designs as long as they do not cause significant headaches.
+ Additionally, readable design is paramount; when writing code, if there are design choices to be made, favor consulting the user when possible.
+ As much as possible, the codebase is meant to be written in a pure, functional style. The exception is when performance is necessary, and then effects are intentionally scoped as local as possible.
+ Use standard Typescript/Javadoc docstrings for function level comments with the following conventions:
    - Use standard tags, e.g., @param and @returns, when possible.
    - If a parameter's use is obvious from its name, the @param tag can be elided.
    - The different parts of a docstring should be short and to the point, appropriate for viewing in a tooltip.
+ Text that lives in an artifact whether in code comments, docstrings, commit messages, etc., should be concise and to the point; a few sentences or bullets rather than paragraphs.
+ When leaving messages and comments in Git and Github (e.g., commits, issues, and pull requests), do not include a postamble marker that Claude created the message/comment or a link to the Claude code transcript. Instead. leave a message "_(Co-created with Claude Code)_" at the end of the message/comment.

## Process Management

+ Scamper issues are filled in Github (https://github.com/slag-plt/scamper/issues)
    - Bugs are marked with the "Bug" type.
    - Features are marked with the "Feature" type.
    - Issues that are blocked, awaiting user input, are marked with the "investigation" or "blocked" label.
