# Scamper server

The back end is a simple database that stores users' files.
The code is in `server/`, an npm workspace of this repository; paths below are relative to the repository root.

The server's documentation is spread out between three files:

+ `docs/server.md` (this file): configuration, execution, accounts, and the API.
+ `docs/server-deployment.md`: hosting and updates.
+ `docs/server-architecture.md`: architectural dec.isions and rationale

You can run an in-memory version of the server with  `npm run dev:server` from the repository root.
`PORT` overrides the default of 3000.

Commonly, you want to run both the front-end and back-end.
This is accomplished via `npm run dev:memory`.
That command starts this server (with an in-memory database) and a front-end wired to it.
See [Running the two halves together](#running-the-two-halves-together) for how the two are connected.

## Configuration

| Variable                   | Meaning                                                        |
| -------------------------- | -------------------------------------------------------------- |
| `DATABASE_URL`             | `mysql://user:pass@host:3306/scamper` — where files are kept. `?ssl={}` after it asks for TLS, for a database on another machine |
| `BETTER_AUTH_SECRET`       | signs sessions; `openssl rand -base64 32`                       |
| `BETTER_AUTH_URL`          | the origin Scamper is served from, **port included**            |
| `SCAMPER_TRUSTED_ORIGINS`  | further origins that Scamper is used at, comma-separated        |
| `PORT`                     | defaults to 3000                                                |
| `SCAMPER_STUB`             | `1` to run in memory with no sign-in — development only         |


`BETTER_AUTH_URL` has to match the browser's address bar exactly, port included.
Anywhere else sign-in fails with `Invalid origin`, and whoever has a session there already gets a 403 for every change, which includes opening a file of text.
`server-up` prints the current value for this reason.
`SCAMPER_TRUSTED_ORIGINS` adds further origins, for a server that people reach by more than one address, or for Vite's dev server.
To add one, write it as the browser shows it, such as `https://scamper.example.edu`, separate it from the others with a comma, and run `scripts/server/server-up`.

Sign-in needs no configuration beyond the secret.
Accounts are made by an administrator, with a script or on their page, and there is no identity provider or mail transport.

**A server with no `DATABASE_URL` refuses to start.**
`SCAMPER_STUB=1` requests the in-memory store explicitly; `npm run dev:memory` sets it.

## Running the server with a database

`docker-compose.yml` in the repository root is how this server is meant to run, in development and in production alike:

```console
cp .env.example .env         # fill in the passwords and the secret
scripts/server/server-up
```

This brings up MariaDB, waits for it to be genuinely ready, creates BetterAuth's tables, starts the server, starts Caddy in front of it, and waits until the whole chain answers.
Upgrading is accomplished via `server-up`:

```console
git pull && scripts/server/server-up --build
```

`--build` is required after any change to `server/` *or* the front end: the images hold copies of both, so editing the source changes nothing until they are rebuilt.
A deployment builds nothing and runs what CI published; see `docs/server-deployment.md`.

### A test server

To try something with several people, or to run the end-to-end tests, one command starts the whole stack with accounts that one knows:

```console
scripts/server/test-server                          # at https://localhost:9443
scripts/server/test-server --address 192.0.2.10    # at that address of this machine
scripts/server/test-server --down                   # removes it, with everything in it
```

| Account                                        | What it is for                       |
| ---------------------------------------------- | ------------------------------------ |
| `user1@example.edu` to `user16@example.edu`    | students                             |
| `instructor@example.edu`                       | runs labs                            |
| `admin@example.edu`                            | administers the server, at `/admin`  |

Each password is what comes before the `@`, such as `user1`.
Each account has its own copy of three projects, from `samples/`: Showcase, Word Count, and Homework.

+ **It always starts anew**, with the code of the checkout and an empty database, so whatever one made there is gone.
  To try a change and keep that, run `SCAMPER_STACK=test scripts/server/server-up --build`.
+ `SCAMPER_STACK=test` has the other scripts work on it too, as in `SCAMPER_STACK=test scripts/server/user-list`.
  What belongs to it is in `.test-server/`, dumps included.
+ It is a compose project of its own, `scamper-test`, and touches no other stack.
  There is one on a machine, and only the scripts of the checkout that started it can update it.
+ **Everyone knows its passwords**, so only its own machine can reach it, unless `--address` names another address of that machine.
+ It has HTTPS, as a deployment has, and because browsers keep no files for a page without it, unless the address is `localhost`.
  The machine signs the certificate itself, so a browser warns about it once.
+ It needs Docker Compose 2.23.1 or newer, and `openssl`.

### Containers

| Service   | What it is                                                     |
| --------- | -------------------------------------------------------------- |
| `db`      | MariaDB. Its port is deliberately unpublished                  |
| `migrate` | Brings the tables up to date at every start, then exits        |
| `server`  | this API, on loopback only                                      |
| `web`     | Caddy: serves the built front end, proxies `/api` to `server`   |

`web` is the only container a browser talks to.
The app and its API share an origin, so the session cookie is first-party: no CORS, and no `SameSite=None`.
The front end is built into an image here (`Dockerfile.web`) rather than deployed elsewhere and pointed at this API; see `docs/server-architecture.md`.

`web` also answers `/config.json` with `{"serverUrl": "/api/v1"}`; see the root `Caddyfile`.
That is how the IDE learns there is a server.
A static deployment has no such file and stays on browser storage.

### Migrating data

When migrating data, there are two sets of tables to consider, in this order:

1. **BetterAuth's** (`user`, `session`, `account`, `verification`).
   It owns them and its CLI creates them.
   The `migrate` service runs that CLI to completion before the server starts, so `up` does it for you.
   It is additive and skips what exists, so it is a no-op on every start after the first.
2. **Scamper's data** (`projects`, `files`, `histories`, `snapshots` and `documents`, in `server/schema.sql`), which reference `user`.
   `applySchema` in `server/src/db.ts` makes the tables that are absent, and changes those of an older version (below).
   The `migrate` service runs it after BetterAuth's CLI, and the server again when it starts, which matters only without Docker.

The CLI (the `auth` package) is a separate build stage, and is kept out of the image that serves requests.
On an empty database it logs `ERROR [Better Auth]: Database schema mismatch` and then makes the tables, which is what a first deployment looks like.

Accounts do not use it: `server/src/admin.ts` goes through BetterAuth's runtime internals.
See `docs/dependencies.md` before upgrading either.

### Changing the tables

**A new table** only has to be added to `server/schema.sql`.
Every start makes the tables that are absent, and one can still go back to an older server.
Its rows have to go with what they refer to (`ON DELETE CASCADE`), or let go of it (`ON DELETE SET NULL`), since the older server deletes that without knowing of them.

**Anything else** about Scamper's tables, such as a new column or data that moves, needs a new version of the database:

1. Change `server/schema.sql`, and raise the number in its line `-- Version`.
2. Add a step to that version in `server/src/migrations.ts`, which says what each half of a step may do.
   `server/src/migrate-projects.ts` is an example.
   A step runs before `schema.sql` is applied, so it finds the tables as the version before left them, and makes itself those that it needs.
   A new database goes through no steps.
3. Make a dump of a database of the version before, and have the tests upgrade it, as `test/server/migrate-projects.test.ts` does.
   One of them compares the result with a new database, which finds what the step forgets.
   Use `mariadb-dump --hex-blob --ignore-table-data=scamper.session scamper` in the database's container.
   What `server-dump` makes also names the database, so the tests would restore it over that one.
4. See that `scripts/server/db-checks` and `db-census` can read both versions.
   They come from main, and the database from the last release.
   `db-checks` has to print the same before and after the step, or the site does not open again.
   If a step is to change what it prints, such as a name, leave that out of it for both versions.
5. Add the version to the table in `docs/server-deployment.md`, which also says what happens to the site.

### Running without Docker

The server is a plain Node process, so it runs directly too — set the variables above and `npm run start:server`, having run `npm run db:migrate --workspace @scamper/server` once against your database.

## Accounts

Accounts are simple email/password pairs, managed via BetterAuth mounted at `/api/auth/*`.
Scamper does not have a mail server to reduce complexity, so the server administrator must add accounts manually.
The administrator creates each account and passes the password to its owner directly.

The owner can change their password and their name under Your account, at the end of the Projects page (`projects.html#account`).
Your Account… in the IDE's File menu leads there, and so does their name at the top of the Projects and Labs pages.

- Changing the password takes the present one, so whoever has forgotten it needs a new one from the administrator.
  It ends their sessions on other computers and in other browsers.
  A page that is open there notices at its next request, or within 30 seconds if it has a file open.
- The name is what others see, in projects, labs and File History.
  It has up to 100 characters, of which some can be seen, and no line breaks or other control characters.
  Nothing keeps two people from having the same one: only the address tells them apart, which `user-list` and the administrators' page show.
  A page that is open already shows the old one until it is loaded again.

They cannot change the address that they sign in with: an administrator does, with `user-chemail` or on their page.
They sign in with the new one from then on, with the same password, and stay signed in where they are.
Scamper sends no mail, so someone has to tell them.

An administrator does all of this at `/admin` ([below](#administrators)), except to the accounts of administrators.
Against the compose stack, the scripts in `scripts/server/` do the same, also to those:

```console
scripts/server/user-add ada@example.edu "Ada Lovelace"   # prints a password
scripts/server/user-list
scripts/server/user-info ada@example.edu    # who they are, and how much they have
scripts/server/user-rename ada@example.edu "Ada Lovelace"   # the shown name, which they can change too
scripts/server/user-chemail ada@example.edu ada.l@example.edu   # what they sign in with
scripts/server/user-chpwd ada@example.edu   # new password, ends all sessions
scripts/server/user-instructor ada@example.edu on   # may run labs, or not any more
scripts/server/user-admin ada@example.edu on        # may administer the server; likewise
scripts/server/user-delete ada@example.edu  # and their files, irreversibly
```

Each runs `server/src/admin.ts` inside the container, because that is the only place the database is reachable from—compose does not publish its port.
Where the database *is* reachable (no Docker), the same commands are:

```console
npm run account -- create ada@example.edu "Ada Lovelace"
npm run account -- chpwd  ada@example.edu
npm run account -- list
```

A password is generated, from an alphabet omitting `0`/`O` and `1`/`l`/`I`.
**It is shown once.**
With `--password` at the end, `user-add` and `user-chpwd` ask for one instead, or read it from a line of their input.
It is never an argument, since everyone on the same machine can see those (#1000).
Passwords are stored hashed, so a lost one is replaced rather than recovered; `reset` does that, and also ends that person's sessions.

`user-instructor` says who may run labs (#904), in which an instructor sees the projects that students start from a link.
Teaching assistants need it too.
Switching it off keeps the labs that someone made, and shows them none of their students' work.
It also ends the sessions of whoever was an instructor, unless they are an administrator (#996).

These commands run against the database, not the running server.
So a page that has a file open learns only within 30 seconds that its session has ended, or that its project is gone.

**Guessing a password** is slowed down, and locks nobody out (#990).
After ten wrong ones in a row someone has to wait a second before the next try, then two, and so on up to a minute.
The right one ends that, and so do ten minutes without a try.
These are counted for each address that signs in to an account, so nobody can keep a person out from somewhere else.
From the same address someone can, for as long as they go on guessing: once the wait is over, it is whoever tries first who gets to.
A campus network often has a single address, so the person tries from another network then, such as that of a phone.
An address without an account is treated the same, so that nobody learns which there are.
Changing one's password, and copying the database, count the wrong ones of whoever is signed in, wherever they are.
`server/src/password-tries.ts` keeps this in memory, so a restart forgets it.
Without Docker, something in front of the server has to set `X-Forwarded-For`, or everyone counts as one address.

`server/src/accounts.ts` has what the scripts and the page of administrators do with accounts.
It writes through BetterAuth's own internals — its hasher, its adapter — so the rows are exactly the ones a sign-up would have written, and signing in cannot tell the difference.

`/api/v1/auth/methods` reports what the server offers, so the login form can say so rather than assume.

Every route but `/api/v1/health` requires a session and answers **401** without one.
The check lives in `server/src/api.ts` rather than the HTTP layer, so the rule is stated where the routes are and a test can pin it.

One exception: when the database is unreachable, those routes answer **503** rather than 401.
Reading a session is itself a query, so a database outage would otherwise make every request look unauthenticated.
`health` reports the database too, so the IDE's heartbeat sees the outage and enters its offline state.

### Administrators

`user-admin` says who may administer the server (#920), and is the only way to become an administrator.
Someone can be an instructor as well, or not: neither makes them the other.
Switching it off ends their sessions, as for instructors.
A page that they have open then shows the accounts until it asks the server again, which it does whenever they come back to it.

Administrators have pages at `/admin`, which nothing in Scamper links to: an overview, the accounts, the log, and the database.

**The overview** says which version of Scamper runs and since when, how much there is of everything, and how many people have a file open.
An instructor who only watches a lab is not counted.
It warns if the last backup is more than two days old, or if there is none.
That is the last one that `server-dump` noted in the log, so a dump made in any other way does not count, nor does a copy that an administrator downloaded: nobody can tell whether they still have it.
With 100,000 files and 100,000 versions its counts take 30 ms, and with a million versions a second or two.

`/admin?page=accounts` lists every account: its role, when it was last active, and how many files are in its projects.
It leaves out their size, since the database would have to read every file for that.
The page of one account, at `/admin?account=<id>`, has the size, and the rest of what `user-info` prints.

Administrators can add and delete accounts there, rename them, change addresses, reset passwords, say who may run labs, and sign someone out everywhere.
Whoever loses their session that way loses it at once, also in the middle of typing: the page asks them to sign in again.
Someone who is just signing in with the old password while it is reset is refused as well.
Signing out everywhere keeps the password, so it stops nobody who signs in at that moment, or a moment later.

No administrator's account can be deleted, signed out, or given a new password or address there, by themselves or by another one.
Only the scripts do that, so that nobody who gets into the page can shut out the others.
They change their own password like everyone else.
Whether they run labs can be changed there, and that signs none of them out.

**Adding a class** takes one line per person, with their address, a comma or a tab, and their name, or the name first.
Two columns of a spreadsheet can be pasted, or of a CSV file, in which names with a comma are in quotes.
A line with a third column is refused, or that would be part of the name.
So the file with the passwords can be pasted again only without that column.
All lines are checked before there is any account.
The page then asks for one account after the other, and shows the passwords.
A password takes about 60 ms of computing, on purpose, so 30 accounts take 3 seconds, and 100 take 9.
As it is one at a time, nobody else notices.

The passwords are shown once, and the page asks before it is left without them.
If the server does not answer in between, Try Again goes on with the rest.
Someone who was added without the page hearing of it gets a new password then.
If the administrator's own session ends in between, the page hides everything, and says after signing in again how many were added.
Reset the passwords of those: the list has them, and says "never" for when they were last active.

**Someone's files** can be looked at, for a student who asks for help, and taken all at once, for one who leaves.
The page of an account lists its projects, and each has a page of its own (`/admin?account=<id>&project=<id>`), with the files as they were when it was opened, or when one last came back to it.
Download All as Zip has a folder for each project, with the names of the files as they are.
Two projects of the same name get different folders, and what no system takes in a folder's name is replaced.
Nothing else on the page waits for a download, so if one never ends, it only takes loading the page again to start another.
Administrators only read files, and only those in projects that the account owns.
What others share with someone is on the pages of their owners.
The page says that they are not told.
They get no part in a project anywhere else: `roleOf` in `server/src/stores.ts` knows nothing of administrators.
`server/src/account-projects.ts` notes in the log when one of them looks at a project, or takes all files, which are then looked at too.
Whoever goes on looking at the same project is noted once an hour, and not for each file.
The server keeps in memory when that was, so it notes the next look after a restart as well.

Whatever is in a file, the server never has a browser show it as a page: each is an `application/octet-stream`, to be downloaded, with `nosniff`.

**The log** is the table `events`, which has for a year what people did with sharing, labs and accounts, whose files administrators looked at, and each sign-in.
Of wrong passwords it has the first, the tenth, the hundredth and so on that come from one address in a row, if there is such an account.
Nobody can tell who typed those, so the entry names only the account.
What a script does is in it too, as done on the server.
It never has what is in a file, nor a link or a password, also not a wrong one.
If someone who is no administrator has 100 entries within an hour, there is one more of each kind from then on, which has the last of it.
The same goes for the wrong passwords of one account.
Nobody does that much by hand, so whoever has 100 entries in an hour used a script, and did more than what is there.
`EventKind` in `src/fs/admin.ts` has everything that is noted, and `shares.ts`, `labs.ts`, `mariadb-accounts.ts`, `account-projects.ts` and `auth.ts` note it, once it is done, and a change only if it changed something.
`admin-routes.ts` notes a copy of the database as it begins, since a part of one is enough to know much, and `server-dump` notes each dump.
If an entry cannot be written, whatever was done still stands, and the server's output says so.

When an account is deleted, its entries stay without saying whose they were, and without the names and addresses that it had before.
Only the entry of the deletion itself has its address.
What goes with the account is noted just before that, as done by whoever deleted it: its labs, and the projects that others could open, which are deleted or pass on to a partner.
So for a lab or a project that is named there, one can still tell whose it was.

Administrators read it at `/admin?page=log`, the newest first, a hundred entries at a time.
They can choose what it is about, whom, and since when, and the address has what they chose.
A name in it is the one that somebody has now, with their address too if anyone else has the same name.

"Last active" is the later of two times: the newest sign-in in the log, and the last time that any of the account's sessions was prolonged.
A session goes on for as long as someone comes back within a week, but BetterAuth prolongs it at most once a day.
So the time shown can be up to a day before the last visit.
It can be further off for someone who has signed out since: that deletes the session, and leaves only the sign-in.
Without either time, the page says "never" if the account is newer than the log's oldest entry, and "not known" otherwise.

**A copy of the database** can be downloaded at `/admin?page=database`, by whoever types their own password once more.
That is for someone who finds the page open, and is no protection against guessing.
It is the file that `server-dump` writes, and `server-restore` takes it. The page itself cannot put one back.
`database-copies.ts` runs `mariadb-dump` for it, which the server's image has, with the options in `server/dump-options.txt`, by which the scripts go too.
The dump is compressed and sent while it is made, so neither the server's memory nor its disk has to hold it, but the browser keeps it until all of it is there.
There is one at a time, and it ends when the page is closed, when the server stops, or when nothing of it has moved for a minute.
If it breaks off, so does the reply, and the page keeps nothing of it.
A very slow download of a large database, of 50 KB/s or so, always breaks off: MariaDB itself gives up once it could send nothing for 60 seconds (`net_write_timeout`).
A copy that has begun goes on for someone who is no administrator any more, or whose session has ended, until their page asks the server again.
The page then ends it, and says so after signing in again.

**The notice for everyone** is one line of text on top of the IDE, Projects, Labs, `/admin` and the documentation, also for people who are not signed in.
Administrators set and remove it at the end of the overview, and can have it end by itself at some time within a year.
It is in the table `notice`, and the log has who set it and who removed it.
It comes with the answers of `/api/v1/health`, which open pages ask for every 20 seconds anyway (`src/app/web/connectivity.ts`), so it takes no request of its own and shows without a reload.
Only the documentation asks for nothing but this.
If it cannot be read, `health` still says `ok`, and the server's output says why.
Pages that are open keep it while the server is away.
Whoever hides it (`NoticeBar.vue`) does not see it again in that browser, but does see the next one, also if that says the same.

All of the page's routes are below `/api/v1/admin`, and answer 403 to anyone who is no administrator.
The one check for that is at the top of `server/src/admin-routes.ts`.
Every request but a `GET` also has to say that it is from a page of Scamper's, while the other routes let one through that does not say.

## The API

Every route mirrors one method of the `FS` interface, so the two stay in step.
A filename is a single percent-encoded path segment.
Everything below is scoped to the signed-in user, and answers 401 without a session (except `health`).
A request gets a 403 if its `Origin` is none that the server knows (`BETTER_AUTH_URL`, `SCAMPER_TRUSTED_ORIGINS`), or if it has none and its `Sec-Fetch-Site` says that another site asks; a script need not send either.

| Method   | Path                              | Meaning                                     |
| -------- | --------------------------------- | ------------------------------------------- |
| `GET`    | `/api/v1/health`                  | liveness (**503** if the database is away), and the `notice` for everyone if there is one (`src/fs/notice.ts`) |
| `GET`    | `{project}/fs/files`              | `{ files: FileEntry[] }`, previews included |
| `GET`    | `{project}/fs/files/{name}`       | the file's bytes, or 404                    |
| `PUT`    | `{project}/fs/files/{name}`       | save the bytes sent, creating if needed     |
| `DELETE` | `{project}/fs/files/{name}`       | delete, and mark its history; or 404        |
| `POST`   | `{project}/fs/rename`             | `{ from, to }`, overwriting `to`; its history moves along |
| `GET`    | `{project}/history/files`         | files with a history, and deletion marks    |
| `GET`    | `{project}/history/files/{name}`  | snapshot **times**, newest first            |
| `GET`    | `{project}/history/files/{name}/{id}` | one version's `{ contents }`, or 404      |
| `POST`   | `{project}/history/files/{name}`  | record `{ contents, force }`                |
| `DELETE` | `{project}/history/files/{name}`  | delete the history of a deleted file for good; only for the owner |
| `POST`   | `{project}/history/files/{name}/has` | `{ contents }`: whether any version `{ has }` exactly these |
| `POST`   | `{project}/documents`             | `{ name }`: the file's `{ docId }` to edit it live; 404; or 409 and a `{ reason }` |
| `GET`    | `/api/v1/live`                    | a WebSocket, for live editing (below)       |
| `GET`    | `/api/v1/projects`                | `{ projects: ProjectEntry[] }`, the last changed first |
| `POST`   | `/api/v1/projects`                | `{ name, from? }`: a new project's `{ id }`, with copies of the files in `from` (`ProjectFiles`); or 404 for one that is missing, 409 for two of one name, and 413 for more than 1,000 or 100 MB |
| `GET`    | `/api/v1/projects/{id}`           | its `ProjectEntry`, also for an instructor of its lab, who does not have it in the list |
| `PATCH`  | `/api/v1/projects/{id}`           | `{ name }`                                  |
| `DELETE` | `/api/v1/projects/{id}`           | delete it for good, with all that is in it; or 409 while others have it |
| `PUT`, `DELETE` | `/api/v1/projects/{id}/archived` | put it out of the way in one's own list, or back |
| `POST`   | `/api/v1/projects/{id}/files`     | `{ from }`: copy files into it; or 409 and the name that is `{ taken }`, and 413 as above |
| `GET`, `DELETE` | `/api/v1/projects/{id}/sharing` | its `{ links, members }` (`Sharing`); no longer share it with anyone |
| `PUT`, `DELETE` | `/api/v1/projects/{id}/sharing/links/{access}` | make its link to `edit` or `view`, unless there is one; end that link |
| `DELETE` | `/api/v1/projects/{id}/sharing/members/{user}` | remove one person, which ends the links too |
| `POST`   | `/api/v1/projects/link`           | `{ link }`: which project it leads to (`ProjectInvitation`), or 404. This changes nothing |
| `POST`   | `/api/v1/projects/join`           | `{ link }`: become a member of the project whose `{ id }` this answers (`JoinedProject`) |
| `DELETE` | `/api/v1/projects/{id}/lab`       | take it out of the lab that it was started from; or 409 while the lab's link works |
| `DELETE` | `/api/v1/projects/{id}/membership` | give up a project that someone else owns   |
| `GET`    | `/api/v1/labs`                    | `{ isInstructor, labs: LabEntry[] }`: those that one runs, the newest first |
| `POST`   | `/api/v1/labs`                    | `{ name, starter? }`: the new lab, which has a link. Its students start with the files of the project `starter` |
| `GET`    | `/api/v1/labs/{id}`               | `{ lab, staff, groups, now }` (`LabDetail`): the groups are the projects started from it, each with who has it and their last edit, and `now` is the server's time |
| `PATCH`  | `/api/v1/labs/{id}`               | `{ name?, starter? }`: the lab as it is then; no starter if that is `null` |
| `PUT`, `DELETE` | `/api/v1/labs/{id}/link`   | make another link, which ends the one before; end it; and answer the lab as it is then |
| `PUT`    | `/api/v1/labs/{id}/staff`         | `{ email }`: add another instructor, and answer the `{ staff }` |
| `DELETE` | `/api/v1/labs/{id}/staff/{user}`  | remove one, or leave                        |
| `DELETE` | `/api/v1/labs/{id}`               | delete it, and leave the projects of its students |
| `POST`   | `/api/v1/labs/link`               | `{ link }`: the lab that a student's link leads to (`LabInvitation`), with the project that they have of it |
| `POST`   | `/api/v1/labs/start`              | `{ link }`: the `{ id }` of their project of that lab, made now or before |
| `GET`    | `/api/v1/admin/accounts`          | `{ accounts: AccountEntry[] }`, the oldest first. Like all below `admin`, for administrators only |
| `POST`   | `/api/v1/admin/accounts`          | `{ name, email }`: the new account's `{ password }`; or 400 and why not; or 409 and the `{ existingId }` of the one with that address |
| `POST`   | `/api/v1/admin/accounts/check`    | `{ people }`: `{ problems }`, with why there can be no account for each of them, or `null` |
| `POST`   | `/api/v1/admin/accounts/deletion` | `{ ids }`: what deleting all of these does (`Deletion`), and does not do it |
| `GET`, `DELETE` | `/api/v1/admin/accounts/{id}` | its `AccountDetail`; delete it, but no administrator's (409) |
| `PATCH`  | `/api/v1/admin/accounts/{id}`     | `{ name }`                                  |
| `POST`   | `/api/v1/admin/accounts/{id}/password` | its new `{ password }`, which ends its sessions; not for an administrator (409) |
| `PUT`, `DELETE` | `/api/v1/admin/accounts/{id}/instructor` | say that they may run labs; or not, which ends their sessions, unless they administer the server |
| `PUT`    | `/api/v1/admin/accounts/{id}/email` | `{ email }`: what they sign in with from now on; not for an administrator (409), nor one that is taken (409) |
| `DELETE` | `/api/v1/admin/accounts/{id}/sessions` | sign them out everywhere, but no administrator (409) |
| `GET`    | `/api/v1/admin/accounts/{id}/projects` | `{ projects: AccountProject[] }`: those that they own, the last changed first |
| `GET`    | `/api/v1/admin/accounts/{id}/projects/{project}/fs/files`, `/fs/files/{name}` | as above, only to read, and noted in the log once an hour |
| `POST`   | `/api/v1/admin/accounts/{id}/zip` | note in the log that one takes all their files, and answer the `{ projects }` that have them |
| `GET`    | `/api/v1/admin/log`               | `{ entries, hasMore }`: the newest 100 entries of the log. Each of these leaves some out: `?kind=` (which can be there more than once), `?person=<id>`, `?since=<time>`, and both `?before=<time>` and `&beforeId=<id>` of the last entry that one has |
| `GET`    | `/api/v1/admin/overview`          | an `Overview`: the version, and how much there is of everything |
| `POST`   | `/api/v1/admin/database/copy`     | `{ password }`, their own: a dump of the database, compressed; or 400 if that is wrong, 409 while there is another one, or without a database |
| `PUT`, `DELETE` | `/api/v1/admin/notice`     | `{ text, endsAt }`: set the notice for everyone, with up to 200 characters, and a time or `null`; or remove it |
| *        | `/api/auth/*`                     | BetterAuth: `sign-in/email`, `sign-out`, `get-session`, `update-user` for one's name, and `change-password`. Its other routes answer 404 (`server/src/auth.ts`) |

The contents of a file may have 8 MB, any other body 1 MB, and one below `/api/auth` 16 KB; a larger one gets a 413.
JSON with more than 20,000 values gets one too, since each can take far more memory than it has bytes.
Of each person, 20 requests are answered at once.
Up to 500 more wait until one of those is done, unread, since each can keep 8 MB in memory for as long as someone takes to send or to read them; any beyond that get a 429 (`server/src/at-once.ts`).
Without a session, nothing that is sent is kept, whatever the answer, except by the routes below `/api/auth` (`server/src/request-body.ts`).

`{project}` is `/api/v1/projects/{id}`, for the project that the files are in.
Releases up to 4.11.0 ask for files without one, and get a 401.
A page of theirs with a file open then says that the session has ended, and once one signs in or declines, it loads again, as the release that the server has now.
`src/fs/admin.ts` has the types for administrators.
A project that one has no part in answers 404, as one that does not exist does, and 403 for what one's role in it does not allow.
A Scratch project answers 403 to being renamed, archived, deleted or shared, and files move out of no other.
`src/fs/projects.ts` has the types.

A lab is there for its owner and for the instructors that they added, and answers 404 to anyone else, also to those who are no instructors any more.
Only its owner may change it; the others get a 403.
It starts with a project of its owner's other than Scratch, or a 409 says so.
Each student starts one project of a lab at most, however often they ask to.
Whoever then follows a link to edit a partner's project of the same lab keeps their own only if something has happened in it, and the answer says which.
`src/fs/labs.ts` has the types.

The listing carries each file's preview.
A `PUT` with an `If-Match` header is refused with a 412 if the file holds other text than the client expects.
The header is the `fingerprint` (`src/fs/fs.ts`) of that text, and without one the save replaces anything.
Every request of the client says which version of Scamper it is, in a `Scamper-Client` header, which the server does not look at yet.
A `Scamper-Account` header with the id of an account has a request answered with a 401 if the session is not that account's.
`rename` is one route rather than a copy-then-delete pair, so an interruption cannot leave a user with two copies or none.
It and `DELETE` change the file and its history in one transaction.

The history routes do **not** mirror the file routes.
Listing and indexing answer with times and deletion marks only; contents come one version at a time from `files/{name}/{id}`.
A history holds up to 200 copies of a file, so a listing never carries contents.
Nor does a page read them all to find out whether one has a certain text: it asks `files/{name}/has`.
In browser storage a file keeps 50 versions, since all of them are written anew with each one (`src/history/policy.ts`).
See `server/schema.sql` for the queries these stand in for.

### Live editing

Pages edit a file together (#902).

A page asks `POST /documents` for the id of the file's document, and opens that over its one socket, the live channel, with [Hocuspocus](https://tiptap.dev/docs/hocuspocus)'s client.
The address of the socket ends in `?project={id}`, for the project that the page shows.
From then on it sends edits rather than the file, and gets everyone else's.
Files cannot be edited where a socket does not get through; see "A file on the server can only be edited live" in `docs/server-architecture.md`.
`src/live/messages.ts` lists what else the two tell each other, such as that the edits are stored.

A page of this site with a session keeps its socket until the session ends or the server stops, and the close code says which.
Without sign-in, only pages that this server's own address serves can connect.

The other routes know of it: reading an open file gives its text of this moment, and saving one becomes an edit that every page sees.

## Running the two halves together

`npm run dev:memory` starts this server and a front end pointed at it.
It is `scripts/dev-memory.mjs`, and it is exactly these two commands, so run them in separate terminals instead if you prefer:

```console
npm run dev:server
npm run dev -- --mode server
```

`--mode server` does two things (see `vite.config.ts`):

1. **Proxies `/api` to this server**, so the browser only ever talks to the Vite origin.
2. **Serves a `/config.json`** naming `/api/v1`, which is how the client learns there is a server at all.
   A plain `npm run dev` has no such file, gets a 404, and stays on local storage.

The proxy makes a development checkout single-origin exactly as production is, so cookie behaviour is the same in both.

`SCAMPER_SERVER_PORT` moves this server (and the proxy that follows it) off 3000.

By default `dev:memory` sets `SCAMPER_STUB=1`, so the back end runs in memory with no sign-in.
Everything is lost when it stops, and there are no accounts, so whoever reaches it may do everything.
So it listens to this computer only, and takes requests only for `localhost` or an IP address: any website could give its own name the address of this computer, and pass for a page of it.

### Developing against a real database

Let compose run the back end and run the front end directly, since the compose copy is a build and has no hot reload:

```console
cp .env.example .env
scripts/server/server-up
scripts/server/user-add you@example.com "Your Name"
npm run dev -- --mode server
```

Then sign in at :5173 with the printed password.
The third step is required: there is no sign-up, so without an account the IDE has nothing to sign in with.

:5173 must be an origin the server accepts a session from.
`.env.example` puts it in `SCAMPER_TRUSTED_ORIGINS`, alongside `BETTER_AUTH_URL` pointing at the stack's own :8080.
Without it, sign-in fails with `Invalid origin`, and a session from :8080 can only look at files, though the browser uses it at :5173 as well.

Use `npm run dev` rather than `dev:memory` here: compose already runs the back end, and `dev:memory` would start a second one on the same port.

To run the server from a terminal instead, publish a database for it and set `DATABASE_URL` and the two `BETTER_AUTH_*` variables in the environment `dev:memory` runs in.

### Determining the file system

`src/app/web/server-session.ts` picks it before the app mounts: no `/config.json` means local storage, a server the user is not signed in to means local storage plus an offer to sign in, and a signed-in user means their files on the server.
A server reporting no sign-in methods is the stub above, which has no accounts, so it is used directly.

Signing in or out reloads rather than swapping the file system mid-session.
