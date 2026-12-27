import type { History } from '../history/history'
import type { FS } from './fs'
import type { ProjectEntry } from './projects'

/** What a page knows about the project that it has open. */
export type OpenProject = Omit<ProjectEntry, 'isArchived' | 'changedAt'>

/**
 * Where the files of a project live, and where their save history lives with them.
 *
 * The two travel together rather than as separate globals because the wrong
 * pairing fails silently and badly: a server-backed file system with a
 * flat-file history would write `.{filename}.history` blobs into the server's
 * file storage, which is exactly the layout the server exists to replace. One
 * object makes that combination unrepresentable.
 */
export interface Backend {
  fs: FS
  history: History
  /** The address of the server's API, if the files are on one. */
  serverUrl?: string
  /** The project that has the files (#903). The command line does not know of any. */
  project?: OpenProject
  /** Whether the files are only in this page, and gone once the page is (#915). */
  isInMemory?: boolean
}
