# Before the next class

As of 2026-12-27, **nobody uses the server until the next class starts.**
So there is no quiet hour to find, no gradual rollout, and no trial with a few accounts: live editing, projects and labs (#465) go to the server in one upgrade, and downtime costs nothing.

- Only the last class's files have to be protected. Until the next class starts, going back is restoring the dump.
- The next class starts cold, so everything has to work on its first day. The time until then is for checking the real server.

Delete this file, and the line about it in `CLAUDE.md`, once the class has started.

## 1. Save the last class's files

- [ ] On the server, `git pull` and `scripts/server/server-dump --keep last-class`.
- [ ] Copy that dump to another machine, for good.
- [ ] Keep the output of `scripts/server/db-census`, to compare with later.

## 2. Upgrade now, without waiting for a release

- [ ] Set `SCAMPER_TAG=latest` in `.env`, and run `scripts/server/server-up --pull always --no-build`.
- [ ] Run `db-census` again, then `doc-check`, and `live-check` through the public address.

The upgrade makes a dump of its own, puts each account's files into its Scratch project, and compares checksums of every file and saved version.
If any differ, the site stays closed; see [Versions of the database](server-deployment.md#versions-of-the-database) for how to go back.
Files that students kept only in their browser are not touched, and appear in Scratch.

## 3. Fix what a new class would run into

- [ ] Decide how many versions a file keeps (#903). It is 50, or about 50 minutes of steady typing; 200 is proposed.
- [x] The offline dialog takes the keyboard from someone who is typing (#954).
- [x] In Chromium, letters can land in the wrong place on a line wider than the editor (#916).

## 4. Rehearse the first day on the real server

- [ ] Have 30 pairs start a lab at once and type, with `npm run load:lab` and test accounts that are deleted afterwards; see [Testing](testing.md).
- [ ] Sign in and run a small lab from the campus network and a lab computer. Only this shows whether live editing gets through there.

## 5. Settle it for the class

- [ ] Make the release and set `SCAMPER_TAG=release`, so that later merges do not reach the class.
- [ ] Add the nightly dump to the crontab; see [Backups](server-deployment.md#backups).
- [ ] Make the accounts of the class.

## If live editing fails once the class has started

Restoring a dump would lose the class's work, and there is no switch for live editing any more (#902, A6).
The way out is the last commit that has it, unless the tables have changed since (`server-up` then refuses):

- On the server, run `git checkout "$(git log -1 --format=%H -S SCAMPER_LIVE -- docker-compose.yml)^"`.
- In `.env`, set `SCAMPER_TAG` to the full SHA of that commit, and add `SCAMPER_LIVE=off`.
- Run `scripts/server/server-up --pull always --no-build`.
