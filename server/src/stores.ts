// What the route layer stores things in. Two implementations: `store.ts` and
// `history-store.ts` keep everything in memory, for tests and for a checkout
// with no database; `mariadb-stores.ts` is the durable one.
//
// Every method takes the id of the user whose files these are. Scoping is a
// parameter rather than, say, a store built per request because it is the one
// rule that must never be forgotten: a query that omits it returns somebody
// else's work. Passing it explicitly means the type checker asks for it.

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
import type { Access, SharedFile, Sharing } from '../../src/live/sharing'
import type { Documents, FileName } from './documents'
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

/** A user's files, one row per file. Mirrors the `FS` interface in src/fs/fs.ts. */
export interface FileStore {
  /**
   * @returns every file of `userId`'s, ordered the way the file drawer expects:
   *          by name, matching `src/fs/opfs.ts` so the two backends agree.
   */
  list(userId: string): Promise<FileEntry[]>

  /**
   * @returns the bytes of `name`, or undefined if it does not exist
   *
   * Bytes rather than a string because a user's files are not all text (#385):
   * an image has to survive a round trip through here unchanged, and text is
   * bytes that happen to be UTF-8.
   */
  read(userId: string, name: string): Promise<Uint8Array | undefined>

  /**
   * Saves `bytes` to `name`, creating it if it does not already exist.
   * @param expected the fingerprint of the text this may replace, or undefined
   *        to replace anything. See {@link mayReplace}.
   * @returns true iff it was saved
   */
  write(
    userId: string,
    name: string,
    bytes: Uint8Array,
    expected?: string,
  ): Promise<boolean>

  /**
   * Removes `name`, and marks its history deleted, which keeps it recoverable. A
   * file with no history stays without one. Either both happen or neither does.
   * @returns true iff `name` existed
   */
  remove(userId: string, name: string, now: Date): Promise<boolean>

  /**
   * Renames `from` to `to`, overwriting `to` if it exists, and moves the history
   * along, overwriting `to`'s. Either both happen or neither does. If there is no
   * history to move, `to`'s stays: a file saved a minute ago has none yet, and
   * must not wipe out weeks of the destination's.
   * @returns true iff `from` existed
   */
  rename(userId: string, from: string, to: string): Promise<boolean>
}

/**
 * A user's save history: one row per recorded version (issue #42). It is renamed
 * and marked deleted along with its file, by the {@link FileStore}.
 */
export interface HistoryStore {
  /** @returns every file with a history, deleted ones included, by name. */
  list(userId: string): Promise<HistoryFile[]>

  /** @returns `filename`'s snapshot times, newest first. No contents. */
  index(userId: string, filename: string): Promise<HistoryIndex>

  /** @returns what `filename` held at `id`, or null if that row is gone. */
  read(userId: string, filename: string, id: string): Promise<string | null>

  /**
   * Records `contents` unless the save adds nothing, applying the same rule the
   * client does (src/history/policy.ts).
   * @param now the server's own clock. A history spans a student's machines, so
   *        two clocks that disagreed would interleave snapshots into an order
   *        matching neither -- the client's timestamp is deliberately not used.
   */
  record(
    userId: string,
    filename: string,
    contents: string,
    now: Date,
    force: boolean,
  ): Promise<RecordOutcome>

  /** @returns whether any version of `filename` is exactly `contents` */
  has(userId: string, filename: string, contents: string): Promise<boolean>
}

/** A document as it is stored, with the file that it is of. */
export interface StoredDocument {
  owner: string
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
  idOf(userId: string, name: string): Promise<string | undefined>

  /** @returns whose file the document `id` is of, or undefined if it is gone */
  ownerOf(id: string): Promise<string | undefined>

  read(id: string): Promise<StoredDocument | undefined>

  /**
   * Gives `name` a document, unless it has one. Its contents stay as they are.
   * @returns the id of the document that it has now, or undefined if there is no
   *          such file
   */
  create(
    userId: string,
    name: string,
    id: string,
    state: Uint8Array,
  ): Promise<string | undefined>

  /**
   * Saves a document and what its file holds, both or neither.
   * @param expected the {@link checksum} of what the file may hold until now
   * @returns false if it holds something else, or if the document is gone
   */
  save(
    id: string,
    contents: Uint8Array,
    state: Uint8Array,
    expected: string,
  ): Promise<boolean>

  /** Deletes the document, and leaves its file. */
  drop(id: string): Promise<void>
}

/** A file that is shared with someone, and whose it is. */
export interface FoundFile extends FileName, Omit<SharedFile, 'owner'> {
  ownerName: string
}

/**
 * Who may open the files of others (#903). It all goes when the file is deleted, and
 * stays when that is renamed.
 */
export interface ShareStore {
  /** @returns who has the file, or undefined if there is no such file */
  sharingOf(file: FileName): Promise<Sharing | undefined>

  /** Makes a link to the file, unless there is one or no such file. */
  addLink(file: FileName, access: Access, token: string): Promise<void>

  removeLink(file: FileName, access: Access): Promise<void>

  /** Removes the member `userId`, or all of them, and every link: all or nothing. */
  remove(file: FileName, userId?: string): Promise<void>

  /** @returns the file that the link `token` is to, or undefined if there is none */
  linked(token: string): Promise<(FileName & { id: string }) | undefined>

  /**
   * Makes `userId` a member through a link, if there still is one. Whoever may edit
   * the file already still may after following a link to view it.
   */
  join(userId: string, token: string): Promise<void>

  leave(userId: string, id: string): Promise<void>

  /** @returns the files that `userId` is a member of, by name */
  sharedWith(userId: string): Promise<FoundFile[]>

  /** @returns the file `id`, or undefined if `userId` is no member of it */
  find(userId: string, id: string): Promise<FoundFile | undefined>

  /**
   * @returns what `userId` may do with the file of the document `docId`, as its owner
   *          or a member, or undefined if nothing
   */
  accessTo(userId: string, docId: string): Promise<Access | undefined>
}

/** @returns what tells `contents` from any others, computed as MariaDB's SHA2 does */
export function checksum(contents: Uint8Array): string {
  return createHash('sha256').update(contents).digest('hex')
}

/** The stores a request is dispatched against. */
export interface Stores {
  /** Only to list them. What they hold goes through `documents`. */
  files: Pick<FileStore, 'list'>
  history: HistoryStore
  documents: Documents
  shares: Shares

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
