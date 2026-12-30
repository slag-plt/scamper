# The Scamper server's architecture

How the two halves of the file system fit together, and the rules a change to either has to respect.

`docs/server.md` covers running the server and its API; `docs/server-deployment.md` covers putting it on a host.

## Cross-origin

There is none.
Scamper is deployed with the static site and this server on **one origin**, so `/api/v1` is a path on the host the IDE is served from, which is the arrangement `npm run dev:memory` reproduces with a proxy.
No reply carries CORS headers, `OPTIONS` is a 405, and session cookies stay `SameSite=Lax` and same-origin.

In production the `web` container is what makes that true: Caddy serves the built front end and proxies `/api` here, so both halves answer on one hostname.

A split-origin deployment is unsupported.
Serving this from a second origin requires an allowed-origin setting, `sameSite: 'none'` on the session cookie, and `trustedOrigins` in `server/src/auth.ts`.

**The server does nothing that a page of another site asks for**, though such a page can have the browser of someone who is signed in ask (CSRF).

- `SameSite=Lax` has the browser leave out the cookie for a page of a different site, but not for one on another host of the same domain.
- So the server answers 403 to a request whose `Origin` it does not know (`BETTER_AUTH_URL` and `SCAMPER_TRUSTED_ORIGINS`, #985).
  Browsers send it with every change, and `Sec-Fetch-Site`, which it goes by otherwise, with everything else.
  A script, which has no cookie of anyone else's, need not send either.
- The WebSocket at `/api/v1/live` checks the `Origin` as well, since a page there could also read what comes back.

Another site may show Scamper in a frame, as course pages can, and what one does there is done by a page of Scamper's.

## Programs of other people

A program runs in the page of whoever opens it, a student's in that of an instructor for instance.
If it could run JavaScript there, it could do all that this person can, such as reading their files or changing accounts.
Two things keep it from that.

The language gives a program no way to the page's own objects: see "What a program may not reach" in `docs/library-development.md`.

And `tag` in the `html` library makes any HTML, which can have scripts in it, so the `Caddyfile` sends a `Content-Security-Policy` with every page.

- Scripts come only from our own files, and from the sounds of WebAudioFont.
  A page can have none within it, which is why `public/js/` has files of a few lines.
- `nosniff` keeps the files of users from being scripts, whatever is in them.
- Forms cannot send anything.

`test/e2e/policy.e2e.ts` tries what a program could do, and opens every page to see that nothing of ours is refused.
The development servers and GitHub Pages do not send the policy, so only that test notices if something new needs an exception.

Neither is a wall like a separate process.
A program can still draw over the page, and lead to another one.

## The client/server boundary

`server/` is an npm workspace of this repository, so npm hoists its dependencies into the root `node_modules` and nothing physically stops a Vue component from importing a server-only package.
ESLint enforces the split:

- `src/` may not import from `server/src/` at all.
- `server/` may import **types** from anywhere in `src/` (`import type`).
  Type-only imports are erased at compile time, so they add no runtime coupling.
- `server/` may import **values** only from the three shared contracts: `src/fs/fs.ts` (the `FS` interface, `FileEntry`, and what counts as a user's own file), `src/history/policy.ts` (when a save is worth recording) and `src/live/text.ts` (what of a file's text a shared document holds).

The rule is a list of forbidden directories rather than "all of `src/` except those three": these globs follow .gitignore semantics, where a pattern matches a path segment anywhere plus everything beneath it and negation does not re-admit a descendant.
Add a line when `src/` grows a top-level directory.

A second guard covers what lint cannot express: `server/tsconfig.json` omits the `DOM` lib, so importing a browser module such as `src/fs/opfs.ts` fails `npm run typecheck:server` with `Cannot find name 'navigator'`.
That is an error rather than a warning, so it blocks `npm run validate`.

The ESLint rules above are *warnings*, since the repository uses `eslint-plugin-only-warn` (#154).
`npm run lint` runs with `--max-warnings 0`, which is what makes them binding.

## Constraints

**Routes must stay versioned and backward-compatible.**
A page that is open while the server is updated goes on with the release that it has, until it is loaded again.
Ship a breaking change as `/api/v2` beside `/api/v1`.
The one exception are the addresses of files without a project, which only releases up to 4.11.0 ask for.
They were taken out (#1006) while no class used the server.

**The server decides what goes into the history.**
It does so by the same rules as the history of files in the browser: both use `src/history/policy.ts`.

**What someone typed is never lost, nor saved over what someone else did** (#363, #884).
Until the server says that an edit is stored, the browser keeps it in `localStorage`: the edit itself, and the text that it made (`src/app/web/unsaved-edits.ts`).

- A page that stayed open merges its edits into whatever others have typed since.
- The edits of a page that was closed are for the next page load or reconnection.
  They are added only if that gives the text that they were made for, and go to a copy otherwise.
- If the server closes a file for good, since it was deleted, replaced or moved, or does not take its edits, nobody can type in it any more.
  The page puts the edits aside, saves them like those of a page that was closed, and opens the file again, or the copy.
- If the document is gone, has refused the edits, or is out of reach, only their text can be saved.
  Such a request says which text it expects in the file, and the server refuses it if there is another (`keep-both.ts`).

Each tab holds a lock (`navigator.locks`) with the name of its entry in `localStorage`, which tells the others that it is still open.
`fingerprint` in `src/fs/fs.ts` may never change, since a released client and the server have to agree on it.

**Several tabs are several pages, as on several computers** (#903).
Only files in the browser need `single-instance.ts`, which lets one tab run.
Whoever opens a second one can go on there: that tab asks the first to save and close everything, and then takes the lock from it (`src/app/web/composables/use-one-tab.ts`).
A tab that cannot save keeps the lock, and one that does not answer within three seconds loses it, and closes its file without saving.
Tabs of one browser share more than two computers do, though:
the settings in `ide-config.ts`, of which each tab changes only what it means to change, and the session.
So when someone signs in or out in one tab, the others start again (`src/app/web/account-change.ts`).
A tab that missed it would work with the next person's files, so each request says whose files the page shows, in a `Scamper-Account` header or in the address of the socket, and gets a 401 if the session is someone else's (`src/fs/account.ts`).

**Every file is in a project** (#903), and so is its history.
A project belongs to one account, and each account has one called Scratch, which `Projects.scratchOf` makes when it is first asked for.
It cannot be shared, renamed, archived or deleted.
Files belonged to accounts at first, and `server/src/migrate-projects.ts` moves those of an older database.
Such a change gives the database a new version: see "Changing the tables" in `docs/server.md`.

- `Projects.roleOf` says who may do what in a project, for every request and every file that is opened live.
  To anyone who has no part in a project, it does not exist.
- A page shows one project, and says which when it connects.
  A file that is not in that project does not open there: the page is told which project it is in, if that is one of theirs.
- Files only ever move out of one's own Scratch, into a new project, and take their history along.
  Everything else copies, and a copy starts without a history.
  Both go through `Documents`, which does all of it or nothing, along with making the project if that is new.
- At most 1,000 files are copied at once, and 100 MB of them, also as someone starts from a lab. One person copies one thing at a time.
  Each copy keeps a connection to the database, and has whoever deletes their account wait.
  Before a copy the database stores what was just typed. The copy itself does not hold up the project that it is from, which one may only view (#986).
  Moving a file does, but that is always one's own Scratch.
- Someone can own 500 projects, each with up to 1,000 files, and 250 MB in all of them (`limits.ts`, #989).
  That counts every version in the histories, also those of deleted files, and the documents that files are edited through, each as at least 4 KB.
  `Projects.usageOf` adds it up from the columns with the sizes, which takes a millisecond for most accounts.
  `Documents` asks before it adds anything, once for all who ask at the same moment, and refuses with a 413 that says why. Such requests can go beyond the limit together.
  What counts is whose project it is, and not who adds something to it.
- Once an account is full, its files open only to view.
  A file that is being edited then is stored first, with a version, so nothing that was typed is lost.
  What is there can still be read, renamed and deleted. A deleted file leaves its history, which counts until its owner deletes that too, in File History.
  Edits that a browser still has for such a file go to the student's own Scratch, or are offered as a download if that is full too.
- When a project gets other files, other names for them, or other people, every page that has a file of it open is told (`project-changed`), and asks for what it shows.

**A project is shared by a link** (#903).
Its owner makes one to edit it, one to view it, or both, and whoever joins by one while signed in is a member from then on, also after the link has ended.
`server/src/shares.ts` makes every change of that.

- Removing someone ends the links too, since they could follow one again.
- Whoever may edit can change, add, rename and delete files, and see earlier versions.
  Whoever may only view gets a read-only connection, and a 403 for all of these.
  Only the owner shares, renames and deletes the project, and a project that others have is not deleted.
- A link leads to the page that lists the projects, `projects.html?join=...`.
  Once someone is signed in, it says whose project that is, has them join it with a button, and then opens the IDE.
  Without the button, any website could have its visitors join a project (#1007). Whoever has the project already gets to it at once.
- `ShareDialog.vue` makes and ends links, and removes people. Both pages have it.
- Scratch is not shared, so Share… on a file in it moves the file into a new project first, with copies of what it imports (`files-to-share.ts`).
  `ShareFileDialog.vue` asks for the rest, and the page of the new project opens with the file and `ShareDialog.vue`, by `#share=<file>` in its address.
- A page that shows a project asks for it again whenever it is told of a change, gets the focus, or could not do something.
  If the project is gone, it says why, saves what it could not store to Scratch, and leaves for the list.
  If one may only view it now, or edit it again, the page loads again.
- A change is in the database first, and then each page of whom it is about is checked again, and has its file closed if it may do more or less than before.
  The page asks for the file again, and so learns what it may do now.
  A document can take a while to load, so a page is also checked once it is connected, or someone removed meanwhile would get in.
  A request that is under way as someone is removed can still be answered.
  One that changes the files, or deletes the project, waits for its turn there, and then has to be allowed to them still (#993).
- When an owner's account is deleted, a project goes to the member who may edit it and joined first (`giveUpProjects`), and is deleted if there is none.
  That is done by another process (`user-delete`), so a page of theirs that is open stays until its session is checked, within 30 seconds.

**A project of a lab is open to those who run the lab** (#904): its owner, and the instructors that they added, for as long as an administrator lets them be instructors.
They have the role `instructor` in it, although nobody shared it with them.

- They may do with its files what those may who edit it. They do not share, rename, archive or delete it, and it is not in their list.
- Whoever has several parts in a project has the role of the first of these: owner, member who may edit, instructor, member who may view.
- `server/src/labs.ts` changes who runs a lab, and has the pages that are open checked, as `shares.ts` does.
  A script changes that in another process (`user-delete`, `user-instructor`), so the live channel also checks every open file once in 30 seconds.
  The page of administrators changes it in the server's own, where `mariadb-accounts.ts` has the pages checked at once.
- Wherever Scamper says who has a project, it also says which instructors can see it, by name (`in-words.ts`): in the bar at the top, in the list of projects, and in `ShareDialog.vue`.

**Those who run a lab see when and where a student last edited each of its projects** (#904).
A student is its owner, or a member who may edit; what an instructor changes does not count.

- `documents.ts` notes it in `lab_projects` wherever it changes files, once that is stored. For what is typed, it keeps each person's last edit until then.
- The place is a Yjs relative position, so it stays at the same text while others type before it. A file that was saved whole while nobody had it open has none.
- An edit that cannot be noted is stored all the same. One that was typed is noted with a later store, if there is one.
- A student who joins a partner loses the project that they started themselves, but only if it is untouched (`Documents.removeUntouched`): nothing was noted in it, no file is newer than its start, nobody else has it, and no lab starts from it.

**Those who run a lab can watch the files of its projects, and nobody is told** (#904).
Such a page says so in the address of its socket (`lab=`), instead of naming the project that it shows.
The server, and not the page, sees to the rest (`live-documents.ts`):

- It may only read, also if whoever watches could edit the file on another page.
- What it says of itself is dropped, so nobody hears of it. It gets `{ is: 'watching' }` back, or it would take a silent connection for a dead one.
- It changes no history. A file gets its last version as the last page leaves that does not watch, and none as a watching one does.
  Only a script that saves whole files without asking for versions gets some while the file is watched, as with any file that is open.

**Whoever has a file open sees who else has, and where they are in it** (#903).
That is Yjs's awareness, which is passed on and never stored.
A page says where its own cursor is, and the server adds whose it is (`server/src/people.ts`), or anyone could pass for somebody else.
`PeopleHere.vue` names everyone at the top of the page, and `codemirror/flags.ts` at their cursors.

**A version in the history names who edited the file since the one before** (#903).
`Documents` collects them as their edits arrive, by the page that each comes from, and `snapshot_authors` keeps them.
A file that is saved as a whole while nobody has it open gets a version at once, by whoever saved it.
A version that someone asks for with other text than the file holds is by them alone.
Text can also get into a file without a version, as in a copy, or the files that a lab starts with.
Before the first new version of a file that is opened or gets another name, what it held until then becomes one, by nobody who is known.
So nobody is named for text that was there before they came.
`FileHistoryModal.vue` shows them once anyone else has edited the file too.

**A folder is a part of its files' names** (#570).
`labs/lab1.scm` is the file `lab1.scm` in the folder `labs`, and the server neither knows nor stores more than that.
It has always taken such names, so releases from before there were folders list these files by their full names.
The IDE finds the folders in the names (`src/app/web/folders.ts`), so an empty one needs a file: New Folder makes the hidden `labs/.folder`.
To rename, move or delete a folder, it does that to each of its files, one request after the other.
If one fails, it stops there and says so; doing the same again takes care of the rest.
(A page that closes in the middle of a file can leave that one in both folders, in browser storage only.)
A new file cannot have the name of a folder, or be in a "folder" that is a file.
Only the client checks that (`refuseNameClash` in `src/fs/fs.ts`), against the names that it has cached.

**One owner of what a file of text holds** (#902).
A file that is edited live is a Yjs document, which `server/src/documents.ts` keeps in memory while a page has it open, and stores within two seconds of an edit.
Every way to read, save, rename or delete a file goes through there, so none can miss an edit that is not stored yet.
There can be only one server process for that reason.

- `files.contents` always has the file as plain text, stored together with the document (`documents` in `server/schema.sql`).
  So listings, dumps and an older server need to know nothing of documents, and a file gets one only when a page opens it.
- Something else can write a file too, like an older server after a rollback.
  A store therefore only replaces the contents that it last saw, by checksum, and otherwise takes in what it finds as an edit.
- A document is for good: edits made offline fit only the one that they were made to.
  A file that is deleted or replaced by something that is not text loses its document, and a page with such edits is told so.
- `server/src/live-documents.ts` passes the edits on and decides when to store, and is the only file that knows of Hocuspocus.
- Everything else on the page, programs included, reads and writes the open file as it is in the editor (`src/app/web/with-open-file.ts`).

**A file on the server can only be edited live** (#902).
Some networks let requests through, but no WebSocket.
There one can read, run and download files and see their history, but not edit them, and the file drawer says why.

- `live-files.ts` finds that out, and goes on trying. Once a socket gets through, the IDE opens the file again to edit it.
- Whoever is typing as it happens can go on, as they can without any network: the browser keeps the edits until a socket gets through.
  If the page is loaded again before that, it saves their text, to a copy if somebody has changed the file.
- What makes or replaces a file sends all of it in a request, and so works there too: New File, uploads, copies, restored versions, and programs that write files.

**The server stamps snapshot times, not the client.**
A history spans a student's machines, and a laptop running ten minutes fast would otherwise sort its snapshots above ones taken later elsewhere.

**`fileExists` is a hot path**, as `src/fs/opfs.ts` documents: module resolution, import steps, and the `file-exists?` primitive a student can call in a loop.
`src/fs/server.ts` caches file names, refreshing them on each listing and updating them on its own writes, so a warm `fileExists` makes no request.

**Only files of up to a million characters are edited live, for now.**
Larger ones, and those that are not all text, open read-only, with an offer to download them; uploading them and reading them in a program work as for any file.
A file that is being edited may grow to two million, so that two people near the limit do not shut each other out.
The limits are there because the one server process has the whole document in memory while a file is open, and stores all of it again up to every two seconds.
They are a judgement (`MAX_NEW_LENGTH` and `MAX_LENGTH` in `server/src/documents.ts`), to be looked at again if students need to edit larger data files.
A higher limit would have to be measured with a class of students, and the database holds no document whose state is over 16 MB.

**The server takes only edits that an editor makes** (#978, #979, #980, #981).
Yjs applies an edit in one go, and the server does nothing else meanwhile, so one page could stop it for everyone.

- `server/src/page-edits.ts` looks at an edit before it is applied: whether it is nothing but text, and within the limits.
  They are far above what somebody types in ten hours without a connection.
- `server/src/apply-in-time.ts` gives up on an edit after two seconds.
  The document in memory is of no use then, so all pages open what is stored again, and send what is missing there.
- A page whose edit is refused is told so, and keeps its text in the browser.
- A document also remembers what was deleted. Once it is too large (`MAX_STATE_BYTES` and `MAX_PARTS` in `documents.ts`), it is made anew from its text.
  Its pages open the file again, and edits made offline before that go the way of those to a file that was replaced.
- `server/src/watchdog.ts` ends the server in production if it is stuck for half a minute, for whatever reason.

**One person cannot use up the server** (#982).
All live editing is done by one process, one thing after the other, so what one page asks for is time that the others wait.

- `server/src/fair-share.ts` keeps count of how long the server works for each person: two seconds at once, and a tenth of its time from then on.
  Whoever is over that waits. Nothing of theirs is refused.
  To open a file counts as if it were the largest there can be, until it is known how long that took. So a few open at once, and the others after them.
  Nothing counts of what a page does that only watches a lab, since that opens hundreds.
- `server/src/live-traffic.ts` takes the messages of all pages in turns, and none from a page that has not read its last answers.
  It ends the connection of whoever has more than 32 MB waiting, either way.
- Someone may have 50 connections (`live.ts`), 100 files open to edit, 2000 to watch in labs, and the same one 20 times (`live-documents.ts`).
  All that is open to edit may have a million parts together, of which one file has at most 300,000.
  A page beyond that is told that the server is not available, and tries again.
- As soon as a session ends, nothing more is taken from its pages, whether or not they close (#998).

**Nobody types under the id of someone else's page** (#983).
Yjs tells the pages of a document apart by a number that each of them makes up, and believes whoever uses it.
`server/src/page-ids.ts` remembers who used each first, so that nobody can hide someone else's cursor, or have what they type without a connection taken for old.
That page brings all that was typed there when it connects, and from then on nobody else may add to it.
Until then anyone may bring back what a server had not stored when it ended, whoever typed it.

## Where the client half lives

- `src/fs/config.ts` reads the site-root `/config.json` that names the server.
  A site without one has no server, so the files are in the browser, which is the common case: a `npm run dev` checkout has no config at all.
  A site that does not answer may have one, and counts as a server that is away.
- `src/fs/server.ts` is `ServerFileSystem`, the `FS` implementation that talks to these routes.
- `src/history/server.ts` is `ServerHistory`, the `History` implementation that talks to the history routes.
  `src/history/flat-file.ts` is the OPFS/CLI one.
- `src/app/web/live-files.ts` opens files to edit them live, over one socket for all of them, and `live-document.ts` is such a file.
  The latter uses Hocuspocus's client, and the browser loads it only if there is a server.
  If that fails, as after a new release, no file can be opened, and the IDE offers to load the page again.
- `src/app/web/local-document.ts` is an open file that is not edited live: one in the browser's storage, which it saves as a whole every few seconds, or one on the server that is only for looking at.
- `src/app/web/ide-config.ts` holds the IDE's own settings — which file was open, which patch notes have been seen — and is **not** an `FS` client.
  It is per-machine state about a browsing session and lives in `localStorage`.
  Not to be confused with `src/fs/config.ts`, which reads the deployment's `/config.json`.
- `src/fs/projects.ts` says what one can do with projects (#903).
  `server-projects.ts` does it by these routes, and `browser-projects.ts` in the browser's storage, for whoever is not signed in.
  Opening a project gives a `Backend` (`src/fs/backend.ts`): its files, their history, and which project it is.
- `src/app/web/page-project.ts` decides which project a page shows: the one in its address (`?project=<id>`), or else the one that was used last, or else Scratch.
  A page shows one for as long as it lives, so opening another one loads a page.
  If the project in the address is an account's and the server does not answer, the page waits for it (`server-session.ts`), since the files in the browser are others.
  If there is no such project, the page goes to the list of projects, which says so and offers to sign in.
- `src/app/projects/` is the page with that list.
  It changes the projects of a browser only while it has the lock of `single-instance.ts`, so not while a tab has the IDE open on them.
- `src/app/labs/` is the page on which an instructor runs labs.
  While it shows one, it asks for the groups again every three seconds, unless nobody is looking.
  `LabDashboard.vue` shows them as tiles, or as a list where there is no live connection. All tiles share one socket.
- A tile is a `WatchedFile`, the document of the file that the group last edited.
  It takes in once a second what was typed (`WatchedText.vue`): thirty editors that draw each keystroke are too much for a slow laptop.
  It scrolls by itself to the last edit, which the page has from the server (`codemirror/watched-editor.ts`), so it is a few seconds behind when students jump to another place.
- A click on a tile, or on a name in the list, opens `LabPreview.vue`: any file of the group, with each keystroke and cursor of theirs, still without telling them.
  Its Open to Edit leads to the IDE (`#open=<file>` in the address), an ordinary page of the project, so whoever has the same file open sees the instructor there.
- `src/app/admin/` has the pages of administrators (#920), of which the address names one.
  The `Caddyfile` serves them at `/admin`, and so does the development server.
  Whatever is done to several accounts is one request for each (`RunDialog.vue`), so that the page knows how far it came.
  Its preview of someone's files (`ProjectFiles.vue`) is the one that a lab has, `src/app/shared/PreviewedFiles.vue`, without the live part, which `LabPreview.vue` adds.
  The zip of all files is made in the browser, by what the IDE exports one project with (`src/app/web/archive.ts`).
  The server, one process on which everybody types, only answers one file after the other, and `server/` needs no library for zips.
  The log says what each kind of entry means in one table, in `sentences.ts`.
  Another kind needs a line there and one in `EventKind` (`src/fs/admin.ts`), and a call of `log.note` where it is done.
- `src/app/web/local-import.ts` offers whoever signs in to copy what is in the browser into their account, once for each project; the browser keeps its own.
  The browser's `.project` file remembers the copy from its start, so a try that broke off goes on with the same one.
  It is offered until it is complete, and only to the account that has the part.
- `src/app/web/project-prefs.ts` holds what the browser remembers of each project: its recent files and open folders.
- Edits that are kept in the browser say which project they are for, and are saved there whichever one the page shows (`bringBackToProject` in `unsaved-edits.ts`).
  If that project is gone, or may only be looked at by now, they go to a file in Scratch.
  They follow a file that has moved to another project only if they were made live, since only a document knows where it is.
  Otherwise they become a file of the same name in the project that it was in.
- `src/fs/index.ts` exposes `setBackend()`, which is the login/logout seam.
  It takes a file system and a history together, so a server file system can never end up paired with a flat-file history writing `.{filename}.history` blobs into the server's file storage.
  `src/app/web/server-session.ts` chooses which one at startup, and `SignInModal.vue` is the sign-in dialog.
  Once signed in, one changes one's name and password on the Projects page (`YourAccount.vue`).
