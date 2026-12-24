# Dependencies and security alerts

Dependabot alerts on this repository fall into two families, and none of them
has yet been a vulnerability a student or a server was exposed to.
This is the standing explanation, so that triage is a lookup rather than an
investigation each time.

+   **The build toolchain** — `vite`, `vitest`, `undici`, and the transitives
    underneath them. These are ordinary patch bumps and are simply taken; see
    *Taking a toolchain bump* below.
+   **`better-auth`**, the running server's auth. Patches are taken; every
    advisory so far has also needed a plugin or a database this deployment does
    not use. See *The `better-auth` advisories*.

## Check the scope first

Every alert carries a scope, and it decides how much the alert matters here:

```console
gh api repos/slag-plt/scamper/dependabot/alerts --paginate \
  -q '.[] | select(.state=="open") | [(.number|tostring), .security_advisory.severity, .dependency.package.name, .dependency.scope] | join(" | ")'
```

+   `runtime` — a package that reaches a built artefact. These matter; treat one
    as real until shown otherwise.
+   `development` — a build or deploy-time dependency: the build toolchain, or
    `auth`, the tool that makes the server's tables. Neither runs while the
    server answers requests.

Scope is a starting point, not the answer. `brace-expansion`, `source-map-js`
and `zod` have all been reported as `runtime` while reaching nothing a browser
loads, and the `better-auth` advisories are `runtime` and genuinely about the
server's auth -- but turn out to need plugins it does not install. Read the
advisory's own "Am I affected?" conditions before either dismissing or acting.

## Taking a new version of `better-auth`

It comes as two packages that are released together:

+   `better-auth`, which the server and the front end
    (`src/app/web/auth-client.ts`) use, so both `package.json` files name it;
+   `auth`, a `devDependency` of the server, for one command: `auth migrate`,
    which makes the tables. Only the `migrate` stage of `server/Dockerfile` has
    it. It replaced `@better-auth/cli`, which stopped at 1.4.

`auth` brings the exact `better-auth` of its own version, so if the two differ,
npm installs a second copy and the tables are made by that one. A pull request
from Dependabot raises only one of them, and so may `npm update`. Raise all three
ranges to the new version instead, run `npm install`, and check that there is a
single version:

```console
npm ls better-auth --all
```

They are held with `~`, which takes patches and refuses the next minor version,
because that may change the tables. 1.7.0 did: it added a required `issuer`
column to `account` and signed in by it, which would have locked out every
existing account until each row was given one. 1.7.3 took it out again. So
before taking a minor version:

+   **Compare the tables.** `getAuthTables({})` from `better-auth/db` lists every
    column. `auth migrate` adds a new column only if it is optional. It refuses
    to add a required one to a table with rows, and to run at all if there is a
    required column that it does not know. Under compose the server then does
    not start.
+   **Rehearse it on one database.** Bring up the compose stack on the old
    version, make accounts and save a file, bring it up on the new one, and sign
    in with the same passwords. `server-smoke` starts from an empty database, so
    it does not show this.
+   **Go back to the old version too**, as a rollback (`SCAMPER_TAG`) would. If
    the new one added a required column, the old one will not start until that
    column is dropped or made optional.
+   **Sign in, rather than ask for `/api/v1/health`**, on a server that runs
    without Docker. Nothing runs `auth migrate` there, and since 1.7 the server
    refuses all sign-ins and sessions if its tables are not as it expects, while
    health still says `ok`.
+   **Read what changed in `internalAdapter`**, which `server/src/accounts.ts`
    uses and which is not a public interface.

## The `better-auth` advisories

Take the patch when there is one. When there is not, read the advisory's own "Am
I affected?" conditions, which must **all** hold. Every one so far has needed a
plugin, a provider or a database that this deployment does not have:
`server/src/auth.ts` configures `emailAndPassword` and nothing else, with no
`plugins` and no `socialProviders`, the database is MariaDB, and rate limits are
kept in memory. Such an alert is dismissed on its own, with the failing condition
as the reason.

Adding a plugin or a provider, or moving either of those stores, can turn a
dismissed advisory into a live one. Go through the dismissed alerts again when
`server/src/auth.ts` gains an option, not only when an alert arrives.

## Taking a toolchain bump

Dependabot opens a PR per package, and they all edit `package-lock.json`, so
merging them in sequence means a rebase per PR. One branch that takes them
together is less work and gives one validated state:

```console
npm update vite undici zod source-map-js brace-expansion
npm run validate && npm run build && npm run test:browser
```

`npm run validate` does not run the browser suite, so a `vitest`,
`@vitest/browser` or `playwright` bump is unverified without the third command
(CI's `browser-tests` job is the backstop).

The `vitest` family is a special case: its packages pin each other at an exact
version, so `npm update vitest` alone cannot move them and fails with
`ERESOLVE`. They have to go together, and npm will still anchor on the old
cluster recorded in the lockfile. Delete those entries and let it re-resolve:

```console
python3 - <<'EOF'
import json, collections
lock = json.load(open('package-lock.json'), object_pairs_hook=collections.OrderedDict)
pkgs = lock['packages']
for k in [k for k in pkgs if k == 'node_modules/vitest' or '@vitest/' in k]:
    del pkgs[k]
json.dump(lock, open('package-lock.json', 'w'), indent=2)
EOF
rm -rf node_modules/vitest node_modules/@vitest && npm install
```

If a package has no release yet that takes a fixed version, `overrides` in
`package.json` can force one. There is one override, for `js-beautify`, which
`@vue/test-utils` brings: its latest version, 2.0.3, still asks for a `glob` and
an `editorconfig` with known flaws. Only its command-line tool loads them, and
nothing here runs that. Remove the override once `npm view js-beautify
dependencies` names newer ones.

A toolchain bump is invisible to a student, so it adds no patch-notes line.

## What is worth acting on

+   Any alert whose scope is `runtime`.
+   Any alert against `better-auth`, which is the running server's auth.
+   Anything reported against a package that no longer has an importer.
    `showdown` was carried for a long time with no `import` anywhere, and simply
    deleting it retired three advisories.
+   Any alert against the build toolchain, which is upgraded rather than
    reasoned about — see *Taking a toolchain bump*. It is cheaper to take the
    patch than to argue that a dev-server flaw cannot be reached.

Prefer dismissing an individual alert with a reason over adding a blanket
`ignore` to `.github/dependabot.yml`.
An `ignore` entry silences a package by name, which would also hide a future,
genuine advisory against the `better-auth` the server actually runs.
