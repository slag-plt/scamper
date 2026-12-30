// How much one account can store (#989). Without a limit, one could fill the disk, and then
// nobody could save any more.

/** The most projects that someone can own, and files that each can have. */
export const MAX_PROJECTS = 500
export const MAX_FILES = 1000

/**
 * The most bytes in all projects that someone owns, with every version of their files. An
 * account with more can be read, and things in it moved and deleted, but nothing is added.
 */
export const MAX_ACCOUNT_BYTES = 250_000_000

/**
 * What a file or a version counts at least, as on a disk. So there can only be so many of
 * them, or adding up their sizes would take the database too long.
 */
export const MIN_BYTES = 4096

/** What someone owns. */
export interface Usage {
  projects: number
  /** Of files and versions, each of at least {@link MIN_BYTES}. */
  bytes: number
}

/** @returns what files or versions of these sizes count */
export const countedBytes = (sizes: Iterable<number>): number =>
  [...sizes].reduce((sum, size) => sum + Math.max(size, MIN_BYTES), 0)
