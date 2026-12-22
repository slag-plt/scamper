# Releasing

A release is a commit on main that changes `version` in `package.json`.
Once this is done, the following actions occur:

- CI tags the images it publishes with that version and moves `release` (`.github/workflows/node.js.yml`).
- Every host whose `.env` says `SCAMPER_TAG=release` deploys it via the `server-sync` cronjob (`scripts/server/server-sync`).
- Every student whose last-seen version is older is shown the patch notes for it the next time they open the IDE (`patch-notes.md`).

Note that ordinary merges do none of this.
They collect on main and reach nobody until someone cuts the next release.

## Patch notes

The notes live in `patch-notes.md` at the root of the repository.
`src/app/web/patch-notes.ts` only parses it.

```markdown
# next

- A sentence a student would recognise.

# 4.3.0

> An optional headline for the release

- What shipped in 4.3.0.
```

A `# <version>` line starts an entry, a `- ` line is one note, and a `> ` line
directly under a heading is that release's headline.
Everything else — blank lines, the comment the file opens with — is ignored.

Notes are written as the work lands rather than gathered at release time, so
they accumulate under `# next` and no pull request has to guess which release it
belongs to.
One line per pull request, one sentence, written for a student in terms of what
they will notice.
Work a student cannot see — a refactor, a test, a CI change, contributor
documentation — adds no line; say so in the pull request instead, so the
omission reads as a decision.

**The text of a note is not Markdown**, despite the file's name.
`PatchNotesModal.vue` renders each one with `{{ item }}` — plain-text
interpolation, no Markdown pass — so a code span or a link reaches students
verbatim, backticks and all. That is what happened to the 4.1.1 notes; name
procedures bare. `test/regressions/patch-notes-plain-text.test.ts` pins it.

`.gitattributes` merges this file by union, so concurrent pull requests append
side by side instead of conflicting.
Nothing may depend on the order of notes within an entry, because that merge
decides it.
There is no other convention to remember: a bullet is a whole line, so two
appends cannot collide into something malformed the way two array elements
could.

## Previewing a release

A pull request that changes the version publishes a **client-side-only** build
of itself to GitHub Pages, and comments the URL:

```
https://slag-plt.github.io/scamper/4.4.0-rc.1/
```

That is the ordinary bundle, unmodified. The IDE decides where files live by
fetching `/config.json` at startup and falling back to browser storage when
there is none; the build emits no such file, and nothing serves one here. So
**signing in, server file storage, and history are not part of a preview**, and
a report that sign-in is broken there is a report about the preview rather than
about the release.

The site holds the release under review in full, and one bundle from every release
that has shipped.
Every candidate stays while its release is under review, so `rc.1` and `rc.2` can
be compared; when the next release starts, those candidates go and the release
they previewed keeps only its bundle.

Since #704 that bundle carries its version in its name and lives at the **root** of
the site, `scamper-embed-<version>.js`, so a shipped release's directory is simply
deleted rather than reduced in place. A release published before that change keeps
its directory and the `<version>/scamper-embed.js` URL it shipped with, and gains a
root-level copy the next time the site is published.

The bundle is kept because a reading on another site loads it by URL and must go on
working after the next release.
It is self-contained and refers to nothing outside itself, so it does not mind being
served from the root.
The live app is still where a shipped release is *looked at* — what survives here
is the embeddable bundle, not a browsable copy of the IDE.

**Deleting a release's bundle therefore breaks any reading pinned to it.**
See `docs/embedding.md`.

`scripts/compose-preview-site` is what decides all of this, and
`test/regressions/preview-site-layout.test.ts` exercises it over fixture trees —
the publish job only runs on main, so that test is the only chance to catch a
mistake before it deletes something.

### Previewing main

Every push to main publishes the same kind of build, always at the same address:

```
https://slag-plt.github.io/scamper/main/
```

It is where to try work that has merged but not been released.
The corner of the IDE says which commit it is, such as `4.11.0-main-c3dbd19`: the last release, then the commit.
The notes under `# next` do not appear in it, since they belong to no version yet.

It is the `preview` job again, so a release publishes both its version and `main/`.
A build of main replaces only the one before it.
It is published once `build` passes, and a merge that another has already overtaken is skipped, leaving `main/` to the newer one.

Never point a reading at `main/`: it changes with every merge, and nothing in it is kept.

### One-time setup

The `preview` job creates the `gh-pages` branch on its first run. Pages has to be
pointed at it once, in **Settings → Pages** (source: *Deploy from a branch*,
branch `gh-pages`, folder `/`), or equivalently:

```console
gh api -X POST repos/slag-plt/scamper/pages \
  -f 'source[branch]=gh-pages' -f 'source[path]=/'
```

## Process

A release is two edits: naming the pending patch notes, and bumping the version.

The notes are usually written already, accumulating under `# next`.
Read what is there and decide the kind of release:

+   `patch`es are for bug fixes or refactoring work that does not impact user-facing interfaces/APIs.
+   `minor` releases are for significant changes to the user-facing experience, APIs, etc.
+   `major` releases are for between-semester updates that include significant revisions to functionality.

Rename the heading to that version and leave a fresh, empty `# next` above it:

```markdown
# next

# 4.4.0

- (the notes stay where they are; only the heading above them changed)
```

The empty entry is required.
Without it, the next two pull requests to add a note each create a `# next` of
their own, and the union merge keeps both instead of reporting a conflict.

Then the bump. While the release is under review it carries a release-candidate
version, so that each preview has a URL of its own:

```console
npm version 4.4.0-rc.1 --workspaces --include-workspace-root --no-git-tag-version
```

Open a pull request with those changes as its only ones.
The `version` check rehearses the whole release — that `package.json`,
`server/package.json`, and both entries in `package-lock.json` agree, that the
version rose, and that a minor or major release has notes filed under its own
number — and then **fails, because a candidate is not a release**.
That is the gate. It stays red while the release is being previewed.

Re-cut as often as the review needs; each one publishes its own preview:

```console
npm version prerelease --workspaces --include-workspace-root --no-git-tag-version
```

When it is ready, drop the suffix:

```console
npm version 4.4.0 --workspaces --include-workspace-root --no-git-tag-version
```

The `version` check goes green, the pull request becomes mergeable, and merging
it releases.
Wait for `publish` to finish, and hosts on `release` pick it up on their next
sync.

A candidate never reaches main, so the images, the version shown in the IDE, and
the notes always agree.

## Landing several pull requests at once

`merge=union` is a rule in `.gitattributes`, which means it is a rule for *your*
git.
GitHub's own merge does not read it.
So a batch of pull requests that each append a note behaves differently than it
does locally: the first merges cleanly, and the moment it lands, every other one
reports a conflict on `patch-notes.md`.

They have not really conflicted, and the fix is to resolve them where the rule
applies. For each one after the first:

```console
git -C <worktree> merge origin/main   # union settles patch-notes.md here
git -C <worktree> push
gh pr merge <n> --squash
```

Then repeat for the next.
Each push restarts CI, so a batch lands one at a time rather than all at once.

None of this affects a single pull request, or concurrent work before it merges
— which is what the union rule is for.
It is only the second and later merges of a batch that need the step.

## Rolling back

If there's a need to rollback to a previous version, put the previous version in `SCAMPER_TAG` on the host.
The next sync deploys it, with no commands and no revert commit.
The fix then goes out as a patch release.

## CI/CD enforcement

Actions only report; a ruleset is what blocks a merge.
Two cover `main` (**Settings → Rules**):

- **Main** — pull requests required, no force-pushes, no deleting the branch.
- **Release criteria** — `build (22.x)`, `database-tests`, `browser-tests`, `server-smoke`, and `version` all have to pass.

`preview` is deliberately not among them.
A preview that fails to publish should not block a release.

Adding a check to that list is a two-step job, in this order: merge the pull request that adds the job first, then add the check.
The reason is the paragraph below — required *before* it exists on main blocks every open branch at once.
This is how `server-smoke` was added; the same commands take the next one, with its own name in place of `server-smoke`.

```console
gh api repos/slag-plt/scamper/rulesets/21264173 > /tmp/ruleset.json
jq '(.rules[] | select(.type == "required_status_checks")
      | .parameters.required_status_checks) += [{"context": "server-smoke"}]
    | {name, target, enforcement, conditions, rules}' /tmp/ruleset.json \
  > /tmp/ruleset-updated.json
gh api -X PUT repos/slag-plt/scamper/rulesets/21264173 --input /tmp/ruleset-updated.json
```

Or the same thing in **Settings → Rules → Release criteria**, which is less to get wrong.

A required check has to *exist* on a pull request in order to pass, and the job producing it comes from that branch's own copy of the workflow.
A branch opened before a check was added therefore stays blocked, showing nothing missing, until main is merged into it.
