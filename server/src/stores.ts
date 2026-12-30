// What the route layer stores things in. Two implementations: `store.ts` and
// `history-store.ts` keep everything in memory, for tests and for a checkout
// with no database; `mariadb-stores.ts` is the durable one.
//
// Every method takes the id of the project whose files these are (see {@link Projects}).
// Scoping is a parameter rather than, say, a store built per request because it is the
// one rule that must never be forgotten: a query that omits it returns somebody else's
// work. Passing it explicitly means the type checker asks for it.

import { createHash } from 'node:crypto'

import {
  fingerprint,
  isBinaryName,
  isHiddenName,
  type FileEntry,
} from '../../src/fs/fs'
import type {
  HistoryFile,
  HistoryIndex,
  Snapshot,
} from '../../src/history/history'
import type {
  AccountDetail,
  AccountEntry,
  Deletion,
  Overview,
  Person,
} from '../../src/fs/admin'
import type { Group, Instructor, LabEntry, LabInvitation } from '../../src/fs/labs'
import type { Access, ProjectEntry, ProjectLab, Role, Sharing } from '../../src/fs/projects'
import type { AccountProjects } from './account-projects'
import type { DatabaseCopies } from './database-copies'
import type { Documents } from './documents'
import type { Log } from './event-log'
import type { Labs } from './labs'
import type { Usage } from './limits'
import type { Notices } from './notices'
import type { Shares } from './shares'

/** How many leading lines of a file the listing carries as its preview. */
export const PREVIEW_LINES = 5

/**
 * Decodes file bytes as UTF-8, tolerating a cut mid-character.
 *
 * Non-fatal on purpose: a preview reads only the first bytes of a file, so the
 * last one can land in the middle of a multi-byte character. That yields one
 * replacement character at the very end, past the lines a preview keeps.
 */
export function decodeText(bytes: Uint8Array): string {
  return new TextDecoder('utf-8', { fatal: false }).decode(bytes)
}

/** Encodes text as the bytes a file holds. */
export function encodeText(contents: string): Uint8Array {
  return new TextEncoder().encode(contents)
}

/**
 * @returns the preview the file drawer shows for `name`, or null for a file it
 *          never displays.
 *
 * Computed server-side, which is the point of having a server: a listing costs
 * one request instead of one read per file. Dotted names carry no preview,
 * matching src/fs/opfs.ts and src/fs/node.ts -- not cosmetic, since a file's
 * saved history can hold fifty whole versions and previewing one would put
 * every past version of every file into a listing that displays none of them.
 * Binary names carry none either: a preview is text, and an image has no
 * opening lines to show (#385).
 */
export function previewOf(name: string, contents: Uint8Array): string | null {
  return isHiddenName(name) || isBinaryName(name)
    ? null
    : decodeText(contents).split('\n').slice(0, PREVIEW_LINES).join('\n')
}

/**
 * @returns true iff a save that expects a file with the fingerprint `expected`
 *          may replace `stored`. It may always save a file that is gone.
 */
export function mayReplace(
  stored: Uint8Array | undefined,
  expected: string,
): boolean {
  // Decoded as the browser does it, so that both take it of the same text.
  return stored === undefined || fingerprint(decodeText(stored)) === expected
}

/** What a record attempt did, mirroring the client's `RecordResult`. */
export interface RecordOutcome {
  recorded: boolean
  head: Snapshot | null
}

/** A project that is to be made. */
export interface NewProject {
  id: string
  ownerId: string
  name: string
  /** The id of the lab that its owner starts it from, if any (#904). */
  labId?: string
}

/** A file that goes into another project. */
export interface Transfer {
  name: string
  /** What it is called there. */
  as: string
  /** Whether it leaves the project that it is in, and takes its history along. */
  isMoved: boolean
}

/** Files of the project `from` that go into another one, in this order. */
export interface Transfers {
  from: string
  files: Transfer[]
}

/** Why files did not go into a project: one is missing, or its name is taken there. */
export type Refused = { missing: string } | { taken: string }

/** What was to be saved is in a project that is deleted by now, or not theirs any more. */
export class ProjectGone extends Error {}

/** Whoever changes a project may only view it by now. */
export class OnlyToView extends Error {}

/** There would be more than there is room for (#989), or than can be copied at once (#986). */
export class TooMuch extends Error {}

/** What a project or a lab is called and the id of whose it is, for the log (#920). */
export interface Owned {
  ownerId: string
  name: string
}

/** The projects that files are in (#903). */
export interface Projects {
  /** @returns the id of the project that `userId` always has, made when it is first asked for */
  scratchOf(userId: string): Promise<string>

  /** @returns what `userId` may do in a project, or undefined if they have no part in it */
  roleOf(userId: string, projectId: string): Promise<Role | undefined>

  /** @returns every project that `userId` has, the last changed first */
  list(userId: string): Promise<ProjectEntry[]>

  /**
   * @returns a project as `userId` sees it, or undefined if they have no part in it. Those
   *          who run its lab have one, though it is not in their list.
   */
  find(userId: string, projectId: string): Promise<ProjectEntry | undefined>

  /** @returns undefined if there is no such project */
  infoOf(projectId: string): Promise<Owned | undefined>

  /** @returns how much `ownerId` has in the projects that they own (#989) */
  usageOf(ownerId: string): Promise<Usage>

  /**
   * Makes a project, with `files` in it if there are any. All of that or nothing.
   * @returns why not, if it was not made
   * @throws if its owner has started one from the same lab before, or if that is gone
   */
  create(project: NewProject, files?: Transfers): Promise<Refused | undefined>

  /**
   * Copies files into a project, or moves them. All of them or none. A copy starts
   * without a history. None of them replaces a file that is there, nor does the history
   * of one that moves replace that of a deleted file.
   * @returns why not, if they were not
   */
  addFiles(projectId: string, files: Transfers): Promise<Refused | undefined>

  // The next three leave a Scratch project as it is, and answer false for one.

  rename(projectId: string, name: string): Promise<boolean>

  /**
   * Puts a project out of the way in the list of `userId`, or back.
   * @returns false also if it is not in their list
   */
  setArchived(userId: string, projectId: string, isArchived: boolean): Promise<boolean>

  /** Deletes a project for good, with its files and histories, but not one that others have. */
  remove(projectId: string): Promise<boolean>
}

/** How a project was shared, once that has ended. */
export interface Unshared {
  links: Access[]
  /** The ids of those who had it. */
  members: string[]
}

/** What a link is to. */
export interface LinkedProject {
  id: string
  name: string
  /** Its owner's name. */
  owner: string
  /** What the link lets one do. */
  access: Access
}

/** Whom projects are shared with. What that lets them do is for {@link Projects} to say. */
export interface SharingStore {
  sharingOf(projectId: string): Promise<Sharing>

  /**
   * Makes a link to a project, unless there is one.
   * @returns the token of the one that there is then: none for a Scratch project, which
   *          stays private
   */
  addLink(projectId: string, access: Access, token: string): Promise<string | undefined>

  /** @returns whether there was one */
  removeLink(projectId: string, access: Access): Promise<boolean>

  /** Removes the member `userId`, or all of them, and every link: all or nothing. */
  remove(projectId: string, userId?: string): Promise<Unshared>

  /** @returns what the link `token` is to, or undefined if there is no such link */
  linked(token: string): Promise<LinkedProject | undefined>

  /**
   * Makes `userId` a member through a link, if there still is one, unless the project is
   * theirs. Whoever may edit already still may after following a link to view.
   * @returns what they may do there by that, if they could not before
   */
  join(userId: string, token: string): Promise<Access | undefined>

  /** @returns whether `userId` was a member */
  leave(userId: string, projectId: string): Promise<boolean>
}

/** A lab that is to be made. */
export interface NewLab {
  id: string
  ownerId: string
  name: string
  /** The project whose files students start with, or null for none. */
  starterId: string | null
  /** The secret part of its link. */
  token: string
}

/**
 * Labs, and who runs them (#904). Someone who is no instructor any more runs none, and
 * their labs stay.
 */
export interface LabStore {
  isInstructor(userId: string): Promise<boolean>

  /** @returns the labs that `userId` runs, the newest first */
  list(userId: string): Promise<LabEntry[]>

  /** @returns a lab as `userId` sees it, or undefined if they do not run it */
  find(userId: string, id: string): Promise<LabEntry | undefined>

  /** @returns undefined if there is no such lab */
  infoOf(id: string): Promise<Owned | undefined>

  /** @returns false if its owner is no instructor, or if it cannot start from that project */
  create(lab: NewLab): Promise<boolean>

  rename(id: string, name: string): Promise<void>

  /**
   * @param starterId a project of the lab's owner, other than Scratch, or null for none
   * @returns whether that is new, or undefined if it is not such a project
   */
  setStarter(id: string, starterId: string | null): Promise<boolean | undefined>

  /** @returns the labs whose students start with that project */
  startingFrom(projectId: string): Promise<Owned[]>

  /** Gives a lab another link, or none. @returns false if it has that already */
  setLink(id: string, token: string | null): Promise<boolean>

  /** Deletes a lab, and leaves its projects. */
  remove(id: string): Promise<void>

  /** @returns those that its owner added, as in `LabDetail` */
  staffOf(id: string): Promise<Instructor[]>

  /**
   * @param email in lower case
   * @returns false if it is not the address of an instructor, or is the owner's
   */
  addStaff(id: string, email: string): Promise<boolean>

  /** @returns whether they were there */
  removeStaff(id: string, userId: string): Promise<boolean>

  /** @returns the ids of the projects in a lab */
  projectsOf(id: string): Promise<string[]>

  /** @returns those projects, as `LabDetail` has them */
  groupsOf(id: string): Promise<Group[]>

  isInLab(projectId: string): Promise<boolean>

  /** @returns whether `userId` runs a lab that a project is in */
  mayWatch(userId: string, id: string, projectId: string): Promise<boolean>

  /**
   * Notes that someone has changed something in a project, for those who run its lab. Only
   * if that is one of its students, who are its owner and those who may edit it by a link,
   * and unless something later is noted.
   */
  noteEdit(edit: ProjectEdit): Promise<void>

  // ---------- for students ----------

  /** @returns the lab that the link `token` leads `userId` to, if any */
  linked(userId: string, token: string): Promise<LinkedLab | undefined>

  /** @returns the lab of each of `projects` that is in one, by the project's id */
  labsOf(projects: string[]): Promise<Map<string, ProjectLab>>

  /**
   * Takes a project out of its lab, unless students can still start from that.
   * @returns whether it is in none
   */
  takeOut(projectId: string): Promise<boolean>

  /** @returns the project that `userId` has started from the lab that the given one is in */
  startedBeside(projectId: string, userId: string): Promise<StartedProject | undefined>

  /**
   * Deletes a project that `userId` has started from a lab, for good, if it is untouched:
   * no edit is noted, no file is newer than its start, nobody else has it, and no lab
   * starts from it.
   */
  removeUntouched(projectId: string, userId: string): Promise<boolean>
}

export interface StartedProject {
  id: string
  name: string
}

/** That someone has changed something in a project. */
export interface ProjectEdit {
  projectId: string
  userId: string
  at: Date
  /** Where, unless they have deleted, renamed or copied files. As in `Group`. */
  where?: { file: string; place: string | null }
}

/** A lab for someone who follows its link, and what the server has to know to start it. */
export interface LinkedLab {
  id: string
  ownerId: string
  starterId: string | null
  invitation: LabInvitation
}

/** A project's files, one row per file. Mirrors the `FS` interface in src/fs/fs.ts. */
export interface FileStore {
  /**
   * @returns every file of `projectId`'s, ordered the way the file drawer expects:
   *          by name, matching `src/fs/opfs.ts` so the two backends agree.
   */
  list(projectId: string): Promise<FileEntry[]>

  /** @returns the names of all files, in the same order */
  names(projectId: string): Promise<string[]>

  /**
   * @returns the bytes of `name`, or undefined if it does not exist
   *
   * Bytes rather than a string because files are not all text (#385):
   * an image has to survive a round trip through here unchanged, and text is
   * bytes that happen to be UTF-8.
   */
  read(projectId: string, name: string): Promise<Uint8Array | undefined>

  exists(projectId: string, name: string): Promise<boolean>

  /** @returns how many bytes the files with these `names` have together */
  sizeOf(projectId: string, names: string[]): Promise<number>

  /**
   * Saves `bytes` to `name`, creating it if it does not already exist.
   * @param expected the fingerprint of the text this may replace, or undefined
   *        to replace anything. See {@link mayReplace}.
   * @returns true iff it was saved
   * @throws ProjectGone
   */
  write(
    projectId: string,
    name: string,
    bytes: Uint8Array,
    expected?: string,
  ): Promise<boolean>

  /**
   * Removes `name`, and marks its history deleted, which keeps it recoverable. A
   * file with no history stays without one. Either both happen or neither does.
   * @returns true iff `name` existed
   */
  remove(projectId: string, name: string, now: Date): Promise<boolean>

  /**
   * Renames `from` to `to`, overwriting `to` if it exists, and moves the history
   * along, overwriting `to`'s. Either both happen or neither does. If there is no
   * history to move, `to`'s stays: a file saved a minute ago has none yet, and
   * must not wipe out weeks of the destination's.
   * @returns true iff `from` existed
   */
  rename(projectId: string, from: string, to: string): Promise<boolean>
}

/**
 * A project's save history: one row per recorded version (issue #42). It is renamed
 * and marked deleted along with its file, by the {@link FileStore}.
 */
export interface HistoryStore {
  /** @returns every file with a history, deleted ones included, by name. */
  list(projectId: string): Promise<HistoryFile[]>

  /** @returns `filename`'s snapshot times and authors, newest first. No contents. */
  index(projectId: string, filename: string): Promise<HistoryIndex>

  /** @returns what `filename` held at `id`, or null if that row is gone. */
  read(projectId: string, filename: string, id: string): Promise<string | null>

  /**
   * Records `contents` unless the save adds nothing, applying the same rule the
   * client does (src/history/policy.ts).
   * @param now the server's own clock. A history spans a student's machines, so
   *        two clocks that disagreed would interleave snapshots into an order
   *        matching neither -- the client's timestamp is deliberately not used.
   * @param authors the ids of who edited the file since the last version
   * @throws ProjectGone
   */
  record(
    projectId: string,
    filename: string,
    contents: string,
    now: Date,
    force: boolean,
    authors?: Iterable<string>,
  ): Promise<RecordOutcome>

  /** @returns whether any version of `filename` is exactly `contents` */
  has(projectId: string, filename: string, contents: string): Promise<boolean>

  /**
   * Deletes every version of `filename` for good.
   * @returns whether there was a history
   */
  forget(projectId: string, filename: string): Promise<boolean>
}

/** A document as it is stored, with the file that it is of. */
export interface StoredDocument {
  projectId: string
  name: string
  /** What the file holds, which something else may have written since. */
  contents: Uint8Array
  /** The document, as Yjs encodes it. */
  state: Uint8Array
}

/**
 * The documents that files are edited through (#902), of which a file has one or
 * none. Each follows its file when that is renamed, and goes when it is deleted.
 */
export interface DocumentStore {
  /** @returns the id of the document of `name`, or undefined if it has none */
  idOf(projectId: string, name: string): Promise<string | undefined>

  /** @returns the project with the file of the document `id`, or undefined if it is gone */
  projectOf(id: string): Promise<string | undefined>

  read(id: string): Promise<StoredDocument | undefined>

  /**
   * Gives `name` a document, unless it has one. Its contents stay as they are.
   * @returns the id of the document that it has now, or undefined if there is no
   *          such file
   */
  create(
    projectId: string,
    name: string,
    id: string,
    state: Uint8Array,
  ): Promise<string | undefined>

  /**
   * Saves a document and what its file holds, both or neither.
   * @param expected the {@link checksum} of what the file may hold until now
   * @param newId for a `state` that starts anew, or a page with the edits of the old one
   *        would double the text
   * @returns false if it holds something else, or if the document is gone
   */
  save(
    id: string,
    contents: Uint8Array,
    state: Uint8Array,
    expected: string,
    newId?: string,
  ): Promise<boolean>

  /** Deletes the document, and leaves its file. */
  drop(id: string): Promise<void>
}

/**
 * The accounts, for those who administer the server (#920). Whoever is signed out or
 * deleted here also loses the files that their pages have open, at once.
 *
 * The log has each change, with `by`, the id of who asks for it. That is undefined for a
 * script.
 */
export interface Accounts {
  isAdministrator(userId: string): Promise<boolean>

  /**
   * @returns whether that is their password
   * @throws AccountProblem if they have to wait first, after too many wrong ones
   */
  hasPassword(id: string, password: string): Promise<boolean>

  /** @returns every account, the oldest first */
  list(): Promise<AccountEntry[]>

  /**
   * @returns the id that an account has, or undefined if there is none. The database would
   *          take one with other capitals for the same.
   */
  idOf(id: string): Promise<string | undefined>

  /** @returns an account with all that it has, or undefined if there is none */
  describe(id: string): Promise<AccountDetail | undefined>

  /** @returns why there can be no account for each of `people`, or null where there can */
  problemsWith(people: Person[]): Promise<(string | null)[]>

  /**
   * Makes an account.
   * @returns its password, which nobody can find out later
   * @throws AccountProblem if there can be none
   */
  create(person: Person, by: string | undefined): Promise<string>

  /** @throws AccountProblem if nobody can have that name */
  rename(id: string, name: string, by: string | undefined): Promise<void>

  /**
   * Changes the address that someone signs in with.
   * @returns the one that they have now, and the one from before, which can be the same
   * @throws AccountProblem if they cannot have it
   */
  changeAddress(
    id: string,
    email: string,
    by: string | undefined,
  ): Promise<{ email: string; before: string }>

  /** Gives someone a new password, and signs them out everywhere. @returns that */
  resetPassword(id: string, by: string | undefined): Promise<string>

  /**
   * Says whether someone may run labs. Whoever may not any more is signed out everywhere,
   * unless they are an administrator.
   */
  setInstructor(id: string, isOne: boolean, by: string | undefined): Promise<void>

  signOut(id: string, by: string | undefined): Promise<void>

  /** @returns what deleting all of these accounts does */
  deletionOf(ids: string[]): Promise<Deletion>

  /** Deletes an account, for good. */
  remove(id: string, by: string | undefined): Promise<void>
}

/** @returns what tells `contents` from any others, computed as MariaDB's SHA2 does */
export function checksum(contents: Uint8Array): string {
  return createHash('sha256').update(contents).digest('hex')
}

/** How much there is of everything, for administrators (#920). */
export type Census = Pick<Overview, 'accounts' | 'files' | 'versions' | 'database'>

/** The stores a request is dispatched against. */
export interface Stores {
  accounts: Accounts
  accountProjects: AccountProjects
  projects: Projects
  shares: Shares
  labs: Labs
  /** Only to list them. What they hold goes through `documents`. */
  files: Pick<FileStore, 'list' | 'names'>
  history: HistoryStore
  documents: Documents
  /** What people did, for administrators (#920). */
  log: Log
  notices: Notices
  census: () => Promise<Census>
  /** Absent in memory, where there is no database to copy. */
  copies?: Pick<DatabaseCopies, 'begin'>
  /** How many people have a file open now. Absent where nobody can, as in most tests. */
  peopleHere?: () => number

  /**
   * Whether the storage behind these is answering, for the health route.
   *
   * Absent for the in-memory stores, which cannot be out of reach: they are
   * this process. Present for MariaDB, where the server can be perfectly well
   * while the database it needs is not -- a state that otherwise looks exactly
   * like "nobody is signed in", because reading a session is itself a query.
   */
  reachable?: () => Promise<boolean>
}
