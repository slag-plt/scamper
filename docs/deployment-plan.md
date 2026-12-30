# Before the next class

As of 2026-12-30, **nobody uses the server until the next class starts.**
So there is no quiet hour to find, no gradual rollout, and no trial with a few accounts: live editing, projects and labs (#465), the fixes of the security review, and limits on what an account can store (#989) go to the server in one upgrade, and downtime costs nothing.

- Only the last class's files have to be protected. Until the next class starts, going back is restoring the dump.
- The next class starts cold, so everything has to work on its first day. The time until then is for checking the real server.

Delete this file, and the line about it in `CLAUDE.md`, once the class has started.

## 1. Save the last class's files

- [ ] On the server, `git pull` and `scripts/server/server-dump --keep last-class`.
- [ ] Copy that dump to another machine, for good, and before the upgrade.
  The upgrade of a large database was rehearsed only from version 2 of the tables, and 4.11.0 has version 1.
- [x] Keep the output of `scripts/server/db-census`, to compare with later.
  It does not belong in the repository, which is public.

## 2. Get `.env` ready

- [ ] Set who may say from which address a request comes, as [TLS](server-deployment.md#tls) describes:
  `WEB_PORT=127.0.0.1:<port>` if HTTPS ends on the same machine, or else `SCAMPER_TRUSTED_PROXIES`.
- [ ] See that `BETTER_AUTH_URL` and all of `SCAMPER_TRUSTED_ORIGINS` start with `https://`.
  With a mix the server does not start.
- [ ] See that every address that people use is one of those. At any other, nobody can sign in or change anything.
- [ ] Set `SCAMPER_TAG=latest`.

## 3. Upgrade now, without waiting for a release

- [ ] Run `scripts/server/server-up --pull always --no-build`.
  If it ends with a warning about who reaches the port, the first point of step 2 is still open.
- [ ] Run `db-census` again. It should say version 3, count as many accounts, files, histories and versions as before, and show no damage in its last two tables.
- [ ] Run `doc-check`, and `live-check` through the public address.
- [ ] Sign in at every address that people use. Everyone has to do that once more after this upgrade.
- [ ] Become an administrator with `scripts/server/user-admin <email> on`, and look at `/admin`.
- [ ] If the static site has a `/config.json` that names a file server, delete that (#1009).

The upgrade makes a dump of its own, puts each account's files into its Scratch project, and compares checksums of every file and saved version.
If any differ, the site stays closed; see [Versions of the database](server-deployment.md#versions-of-the-database) for how to go back.
Files that students kept only in their browser are not touched, and appear in Scratch.

## 4. Fix what a new class would run into

- [x] Keep 200 versions of a file on the server instead of 50, which are about 50 minutes of steady typing (#953).
- [x] The offline dialog takes the keyboard from someone who is typing (#954).
- [x] In Chromium, letters can land in the wrong place on a line wider than the editor (#916).

## 5. Rehearse the first day on the real server

- [ ] Have 30 pairs start a lab at once and type, with `npm run load:lab` and test accounts that are deleted afterwards; see [Testing](testing.md).
- [ ] Sign in and run a small lab from the campus network and a lab computer. Only this shows whether live editing gets through there. If it does not, files on the server cannot be edited there.

## 6. Settle it for the class

- [ ] Make the release and set `SCAMPER_TAG=release`, so that later merges do not reach the class.
- [ ] Add the nightly dump to the crontab; see [Backups](server-deployment.md#backups).
- [ ] Make the accounts of the class, and say with `scripts/server/user-instructor <email> on` who may run labs.
