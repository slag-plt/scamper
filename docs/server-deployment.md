# Deploying the Scamper server

Putting the server on a host, and keeping it current.
The reader here administers a machine and need not touch the code: everything below runs the images CI publishes.

`docs/server.md` covers configuring and running the server itself, and is worth having open alongside this — in particular its Configuration table, since `.env` is where the two meet.

## Initial deployment

Everything runs on one host, from one command.
The host needs Docker with Compose v2 and git, and nothing else: no Node, no build tooling, and not enough memory to build, since it runs the images CI published.

```console
git clone <this repo> scamper && cd scamper
cp .env.example .env          # then fill it in -- see below
scripts/server/server-up --pull always --no-build
scripts/server/user-add ada@example.edu "Ada Lovelace"
scripts/server/user-admin ada@example.edu on
```

That is the whole deployment.
Ada is an administrator now, and can add everyone else at `/admin`, a whole class at once; see [Administrators](server.md#administrators).
It pulls the three images, brings up MariaDB, waits for it, runs the migrations to completion, starts the API, starts Caddy in front of it, waits until the chain answers, and prints the URL.

On a host that has never run a release, put `latest` in `SCAMPER_TAG` for the first deployment and move it to `release` once one exists.

`server-up` passes flags through to `compose up`.
`--pull always` takes the published image rather than the host's existing copy.
`--no-build` turns a missing image into an error instead of a build; Compose builds any service carrying a `build:` section whenever its tag is absent, and the front-end build is what a small host runs out of memory doing.
A host with memory to spare can omit both and run `server-up --build` from the checkout.

## Image locations

`.github/workflows/node.js.yml` builds three images and pushes them to ghcr.io on every push to main whose tests pass:

| Image | What it is |
| --- | --- |
| `ghcr.io/slag-plt/scamper-web` | Caddy and the built front end |
| `ghcr.io/slag-plt/scamper-server` | this API |
| `ghcr.io/slag-plt/scamper-migrate` | what makes the tables, and brings them up to date |

Every build is tagged `latest` and with its own commit.
A build whose commit changed the version in `package.json` — a release — is tagged with that version as well, and moves `release`.
`SCAMPER_TAG` in `.env` chooses which of them a host follows, and so how often it deploys at all:

| `SCAMPER_TAG` | What the host runs | When it deploys |
| --- | --- | --- |
| `release` | the last version bump | when the version changes |
| `latest` | the head of main | every merge |
| `3.6.0`, or a commit | that build and no other | never, until the line changes |

`release` is the default.
`APP_VERSION` comes from `package.json`, so on `release` the version a student sees, the patch notes they are shown, and the code they are running all agree.

`latest` suits a staging host, or a server with no students on it.

To see what a floating tag currently points at:

```console
docker image inspect ghcr.io/slag-plt/scamper-web:release \
  -f '{{index .Config.Labels "org.opencontainers.image.version"}}'
```

The packages are private, so a host needs one `docker login ghcr.io` with a token that carries `read:packages`.

`latest` is a shared name.
On a development machine, `docker compose pull` overwrites whatever `server-up --build` last built, and a later `server-up` then starts main's image rather than the working tree without saying so.
`SCAMPER_TAG=dev` in a local `.env` keeps the two apart.

Runners and the usual host are x86, so the published images are `linux/amd64` only.
On an ARM Mac they pull and run emulated; `server-up --build` is the better local option.

## Filling in `.env`

Five values matter:

| Variable | What it must be |
| --- | --- |
| `MARIADB_PASSWORD`, `MARIADB_ROOT_PASSWORD` | letters and digits only — they go into a connection URL as-is |
| `BETTER_AUTH_SECRET` | `openssl rand -base64 32` |
| `BETTER_AUTH_URL` | **the origin a browser will show**, scheme and port included |
| `WEB_PORT` | the port the platform forwards public traffic to, with `127.0.0.1:` in front if that is on the same machine ([TLS](#tls)) |
| `SCAMPER_TAG` | which images to follow — `release`, `latest`, or a version to pin |

`BETTER_AUTH_URL` is again the common source of trouble.
If it does not match the address bar exactly, sign-in fails with `Invalid origin`, and nobody can change anything there.
If people reach the server by more than one address, the others go into `SCAMPER_TRUSTED_ORIGINS`, separated by commas.
All of them have to be `https://` if `BETTER_AUTH_URL` is, and `http://` if that is, since it decides how the session cookie is sent.
With a mix the server does not start, and `server-up` leaves the old one running.
If the platform terminates TLS and forwards to the container, the browser sees `https://`, so this must say `https://` too, even though Caddy serves plain HTTP inside.

`WEB_PORT` is whatever the host forwards public traffic to, usually `80`.
`SERVER_PORT` stays on loopback and needs nothing.

## TLS

The root `Caddyfile` binds `:80` and does not request a certificate, which is correct when the platform in front terminates TLS, the common case on a managed host.

That platform has to say whose request it passes on, in `X-Forwarded-For`.
Wrong passwords are counted by that address (see "Accounts" in [server.md](server.md)), and BetterAuth refuses further sign-ins from one after 100 without a 10-second pause.
If the platform does not say it, the whole site counts as one address.
The `ipAddress` column of the `session` table shows which addresses the server sees.

Nobody else should be able to say it, or they could guess passwords from as many addresses as they like (#992).
That depends on where TLS is terminated:

- **On the same machine:** set `WEB_PORT=127.0.0.1:8080`, with the port that you use, so that nothing else reaches Caddy.
  Leave `SCAMPER_TRUSTED_PROXIES` out: Docker shows these connections with an address of its own, a private one, which Caddy believes.
- **On another machine:** set `SCAMPER_TRUSTED_PROXIES` to its address, or to several with spaces in between.
  A firewall that lets only that machine reach `WEB_PORT` is better still, since without one people can sign in there without HTTPS.

With neither, Caddy believes whoever connects from a private address, and `server-up` says so each time.

The platform also has to pass WebSockets on, and leave them open.
Without them, nobody can edit any file, only look at it, run it and download it.
To find out, hold one open through the public address for ten minutes, with any account:

```console
scripts/server/live-check https://scamper.example.edu ada@example.edu
```

To have Caddy obtain its own certificate instead, replace `:80` in the `Caddyfile` with the hostname, remove the block that trusts a proxy, and publish 443 as well.
Caddy handles Let's Encrypt itself, provided the name resolves to the host and both ports are reachable.

## Upgrades

```console
git pull                                            # what lives on the host
scripts/server/server-up --pull always --no-build   # everything
docker compose pull web                             # front end only
docker compose up -d --no-deps web
```

`git pull` updates the files the host reads for itself: the compose file and the scripts.
The code is not among them; it arrives in the images, so the second line is the upgrade.

The last two swap Caddy alone, leaving the API's uptime, the database, and every session untouched.
See [Updating the front end alone](#updating-the-front-end-alone).

`server-up` first fetches or builds all images, then runs the migrations, by `db-migrate`, and replaces the server only once they have worked.
So if any of that fails, the old site stays up.
Only if the database has to be upgraded too is the site down for a while: see [Versions of the database](#versions-of-the-database).
A plain `docker compose up -d` stops the old server before the migrations, and goes past the checks that `db-migrate` makes.

On a pinned host, put the new version in `SCAMPER_TAG` and run the same `server-up`.
Rolling back is putting the old version back.
If the database has been upgraded since, that also takes a dump from before, and `server-up` says so.

Take a dump first if the change touches storage; see [Backups](#backups).

MariaDB's version is written out in `docker-compose.yml`, and a pull request raises it.
MariaDB cannot go back to an older version, so never lower it on a host that has run the newer one.

### If live editing fails

Files are always edited live (#902). There is no switch for that any more, so a line `SCAMPER_LIVE=off` in `.env` does nothing.
Restoring a dump would lose what was written since, so the way out is the last commit that has the switch.
It can use the same database, unless a table has changed since: `server-up` then refuses.
Whatever was merged after it is missing there.

1. On the host, run `git checkout "$(git log -1 --format=%H -S SCAMPER_LIVE -- docker-compose.yml)^"`.
2. In `.env`, set `SCAMPER_TAG` to what `git rev-parse HEAD` prints, and add `SCAMPER_LIVE=off`.
3. Run `scripts/server/server-up --pull always --no-build`, or with `--build` instead if there are no images of that commit.
4. Have everyone reload the page. One that was open before cannot edit any file.

To come back, run `git checkout main`, put the old `SCAMPER_TAG` back, and run `server-up` again.

## Updating the front end alone

The front end is baked into the `web` image, so a change to it needs a rebuild.
`server-up --build` recreates every container, re-running migrations and restarting the API.
To rebuild and swap only the front end:

```console
scripts/server/web-update
```

That rebuilds only the front-end image and swaps only that container (`--no-deps`), leaving the API's uptime, the database, and everyone's session untouched.
About ten seconds, of which Caddy is down for one.

`web-update` builds, so it belongs on a machine that can.
A host running published images pulls instead, with the two commands from [Upgrades](#upgrades):

```console
docker compose pull web
docker compose up -d --no-deps web
```

If even that is too much, `docker-compose.override.yml.example` switches `web` to serving a directory on the host:

```console
cp docker-compose.override.yml.example docker-compose.override.yml
scripts/server/server-up          # once, to apply the mount
```

From then on, putting new files in `dist/` — `npm run build`, or an rsync from elsewhere — is live immediately, with no container touched at all.
`web-update` notices the mount and rebuilds `dist/` instead of an image.

The cost is that what is served no longer corresponds to any image: `git log` stops describing what students are running, and a half-written `dist/` is live the moment it lands.
Prefer `web-update` unless the live directory is wanted.

Compose loads `docker-compose.override.yml` **only when no `-f` is passed**.
The scripts in `scripts/server/` name their compose files explicitly, so they list the override too when it exists; otherwise they would recreate `web` without the mount.

```console
scripts/server/server-down          # stop; the database is kept
scripts/server/server-down --wipe   # stop and destroy every account and file
scripts/server/db-census            # how much is in the database, and signs of damage
scripts/server/db-checks            # checksums, to compare before and after a migration
scripts/server/db-migrate           # the migrations alone, without starting the new version
scripts/server/doc-check            # whether each file and its live document agree
```

Each wraps `docker compose` (`up -d`, `down`, `down -v`, and `mariadb-dump` through `exec`) with guard rails the bare commands lack: a `.env` check, a wait for health, and a typed confirmation before anything irreversible.

**`down` does not delete data.**
The database lives in the named volume `scamper-db`, which survives it.
Only `--wipe` (`down -v`) removes it, and there is no undo; take a `server-dump` first.

There is no deployment script; the compose file states how the server is started, restarted after a crash, and pointed at its database.

The server also ends by itself once it has been stuck for half a minute, and says `The server is stuck, and ends.` in its log.
Compose starts it again. A server that runs without Docker needs something else that does, such as systemd with `Restart=always`.

## Backups

```console
scripts/server/server-dump                   # dumps/scamper-<time>.sql.gz
scripts/server/server-dump --keep pre-live   # dumps/kept/, which nothing deletes
scripts/server/server-dump --nightly         # dumps/nightly/, the newest 14
scripts/server/server-restore <dump>
```

`server-sync` makes a dump before each deployment, and keeps the newest twenty in `dumps/`.
Between deployments nothing does, so add a nightly one to the crontab:

```crontab
0 9 * * * /root/scamper/scripts/server/server-dump --nightly >> /var/log/scamper-dump.log 2>&1
```

The page of administrators warns if the last dump is more than two days old, which it knows from the log.
The log takes a note of each that `server-dump` makes, and if it cannot, the dump stands all the same.
An administrator can also download one, at `/admin?page=database`; see [Administrators](server.md#administrators).

A dump is only kept if it is complete.
They all are on the same disk as the database, so copy one elsewhere now and then.
It holds every student's files and password hash, so only the account that makes dumps can read them, and enter `dumps/`.

`server-restore` puts **everything** back to what the dump holds, and everyone has to sign in again.
It first dumps what is there now, into `dumps/kept/`, so it can be undone the same way.
The log goes back too, so it has no note of the dump itself, and the administrators' page can warn until the next one.
If it fails halfway, it says how to go back, and neither `server-up` nor `server-sync` starts the server until that is done.

`db-census` shows no names and no contents.
It has how much the ten accounts store that store the most, to choose limits by (#989).
Its last two counts are signs of damage: compare them with those from before a deployment.

`doc-check` compares each file that is edited live with its document, and tries the others.
It shows no names either, only the ids of files to look into, and fails if any file is damaged or would change.
Run it right after the upgrade that brings live editing, since a file only gets its document when a page first opens it, and now and then after that.
If it finds a damaged file, make a dump with `--keep` first and then report the ids: the next page to open the file takes the file's text for the right one, and what was wrong can no longer be seen.

## Versions of the database

The tables of the database have a version, apart from that of Scamper.
It goes up when a table changes, and stays when there is only a new one.

| Version | What is new |
| --- | --- |
| 1 | what every release up to 4.11.0 has. The database does not name a version yet |
| 2 | files belong to projects, and no longer to accounts (#903). Each account gets a project called Scratch with all of its files |
| 3 | the database keeps the size of every file and version, how each file begins, and a checksum of each version (#984, #988, #989) |

The database keeps its version in the table `schema_versions`, and `db-census` prints it.
The images have the one that they need, in `server/schema.sql`.
`server-up` compares the two, also when `server-sync` runs it.
If the database is newer, it refuses, and leaves the site as it was.
If it is older, `server-up` upgrades it:

1. It checks that the disk has room for 2.5 times the largest table, and stops the server.
   Pages that are open say that the server does not answer, and keep trying.
2. It makes a dump in `dumps/kept/`, whose name ends in `before-version-2.sql.gz` for that version, and takes checksums of every file and every saved version of one.
3. It changes the tables.
   For version 2, that takes about half a minute for each GB.
4. It takes the checksums again.
   Only if every file and every saved version is still there, with the same owner, name, time, and contents, does the site open again.

**So on a host with `server-sync`, the site is down for a while within minutes of such a release.**
Make the release when nobody works on the server.
Copy the dump to another machine afterwards.

If something goes wrong, the output of `server-up` or the log of `server-sync` says which of these it is:

| What happened | The site | What to do |
| --- | --- | --- |
| The disk had no room to begin with | was never down | Make room. `server-sync` keeps trying |
| It ended before the database was changed, as when no dump could be written | is back, with the old version | Put right what the message says, and run `server-up --no-build`. `server-sync` tries this version once and then leaves it, or the site would be down every five minutes |
| It stopped half way | stays down | Nothing is lost. Put right what the message says, and the next `server-up` or `server-sync` goes on from there |
| The checksums differ | stays down | Make another dump with `--keep`, to find out why, and then go back |

After a power cut or a crash there may be no message.
The next `server-up` or `server-sync` finds out which it is, and either starts the old version again or goes on.

Until it is done, use these scripts and not `docker compose up`, which opens the site without comparing anything.

**To go back,** first put the old version in `SCAMPER_TAG`, and then restore the dump with `server-restore`.
The other way round, it would be upgraded again at once.
What was done since the dump is lost.

**To try it on a copy first,** use another machine, or at least another folder.
There, `COMPOSE_PROJECT_NAME` is what keeps it away from a real server on the same machine.

```console
git clone https://github.com/slag-plt/scamper.git scamper-rehearsal
cd scamper-rehearsal
cp .env.example .env
```

In `.env`, set new passwords and a new secret, and `SCAMPER_TAG` to the version of Scamper to try.
Change these three, and add the last:

```
WEB_PORT=127.0.0.1:8090
SERVER_PORT=3090
BETTER_AUTH_URL=http://localhost:8090
COMPOSE_PROJECT_NAME=scamper-rehearsal
```

The address in `WEB_PORT` keeps other machines out, since these are real accounts and files.
Then restore a dump of the real database, which is upgraded as it is restored:

```console
scripts/server/server-up --pull always --no-build
scripts/server/server-restore <dump copied from the host>
```

Give one account a new password with `user-chpwd`, sign in as it, and open a file, its history, and the history of a deleted file.
At the end, `scripts/server/server-down --wipe` removes the database.
Then delete the whole folder: the dumps in it hold everyone's files and password hashes.

## Keeping up with main

`scripts/server/server-sync` runs the upgrade above under cron, so a release reaches the server without anyone logging in:

```console
crontab -e
```

```crontab
PATH=/usr/local/bin:/usr/bin:/bin
*/5 * * * * /root/scamper/scripts/server/server-sync >> /var/log/scamper-sync.log 2>&1
```

It pulls what the host reads for itself, pulls the images, and deploys **only if they are not what it last deployed**, comparing the image IDs behind the tags, since the tag itself reads the same either way, and the compose file.
What it last deployed is in `.sync.deployed`; delete that file to have it deploy again.
On the default `release`, merges accumulate and a version bump is what ships.
A run with nothing to do exits silently, so the log holds one entry per deployment rather than one every five minutes.
When there is something to do, it dumps the database and hands over to `server-up --no-build`.
If that fails, the next run tries again, with [one exception](#versions-of-the-database).
After `server-down` it does nothing until the next `server-up`.
A server stopped with `docker compose stop` is left alone until there is something new to deploy.

A release whose images CI has not finished building is not an error: the pull fails, the run reports it and stops, and the next run five minutes later finds them.

Note that the host follows **main** for the files it reads itself and the **release** for the code.
A compose change therefore lands as soon as it is merged, against whatever release is running.
(The `Caddyfile` is in the `web` image, and comes with the release.)
A change that only makes sense alongside the code it ships with should go out with that release.

Compose decides the rest: a container whose image ID has not changed is left alone, so a run that finds nothing restarts nothing.

Five things to get right on the host:

- **An HTTPS remote.**
  Cron has no ssh-agent: `git remote set-url origin https://github.com/slag-plt/scamper.git`.
  The repository is public, so this needs no credentials.
- **A login for the images.**
  They are private: run `docker login ghcr.io` once, as the user whose crontab this is.
- **`PATH` in the crontab.**
  Cron's is short, and `docker` is usually not on it.
- **A checkout with no local edits.**
  `git pull --ff-only` refuses to run over them.
  `.env` and `docker-compose.override.yml` are gitignored and so are safe; a hand-patched `Caddyfile` is not, and the failure is loud in the log.
- **`SCAMPER_TAG=release`.**
  Pinning a version instead is the off switch — the pull then fetches the same digest every time and nothing is ever deployed.
  That, and putting the *previous* version there, is the rollback when a release turns out to be bad: no commands, no revert commit, live within five minutes.

Nothing pushes from CI; the host polls, so nothing inbound is needed — no key, no open port, no webhook.
Latency is up to five minutes.

## Building images off-host

It does not have to: the published images are what a host runs, and the front-end build (`npm ci` plus Vite) is the most memory-hungry step in this repository.
This section covers running something CI has not published — an unmerged branch, or a change not going to main.

Build it elsewhere, under the name the compose file expects, and ship it:

```console
docker buildx build --platform linux/amd64 \
  -f Dockerfile.web --target runtime \
  -t ghcr.io/slag-plt/scamper-web:local --load .
docker save ghcr.io/slag-plt/scamper-web:local | gzip > web.tar.gz
scp web.tar.gz host:                       # then, on the host:
#   gunzip -c web.tar.gz | docker load
#   SCAMPER_TAG=local in .env, and server-up --no-build
```

`--platform` is not optional from an ARM Mac: an arm64 image will not start on an x86 host, and the failure is an exec-format error at run time rather than anything at build time.

The other way is to leave the front end out of an image entirely and serve a directory on the host:

```console
cp docker-compose.override.yml.example docker-compose.override.yml
scripts/server/server-up --pull always --no-build   # once, to apply the mount
rsync -a --delete --delay-updates dist/ host:scamper/dist/
```

Caddy then serves that directory directly, and putting new files there is the whole update.
`--delay-updates` is required: Caddy reads each file per request, so a half-transferred `dist/` is live while it transfers.
The cost is that what is running no longer corresponds to any image; see [Updating the front end alone](#updating-the-front-end-alone).

## The static deployment

`npm run deploy` rsyncs a build to a plain web server, where the absence of a `/config.json` keeps the IDE on browser storage: no accounts and no server.
That deployment and this one are independent, and a site can offer both.

**Do not give a static deployment a `/config.json`** that names a file server.

- Programs can make any HTML. The `Content-Security-Policy` in the `Caddyfile` keeps that from running JavaScript, and a plain web server sends none.
  With accounts, a program that someone else wrote could then act as whoever opens it (#1009).
- The front end and the API would be on different origins, which is unsupported; see `docs/server-architecture.md`.
