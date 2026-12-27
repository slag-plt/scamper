import type { Awareness } from 'y-protocols/awareness'
import type * as Y from 'yjs'
import type { Person } from './person'

/**
 * A text file that is open: the one owner of its text. An editor shows the text
 * and edits it, and whoever else wants it reads it here. Getting the edits to
 * where the file is stored is the owner's business alone (#902).
 */
export interface OpenFile {
  /** The file's name, which changes if it is renamed. */
  readonly name: string
  readonly text: Y.Text
  /**
   * Whether the file is for editing, or for looking at only. With 'cut-off', that is for
   * want of a live connection, and it can be opened again once there is one.
   */
  readonly access: 'edit' | 'view' | 'cut-off'
  /**
   * What became of the edits made here: stored or discarded, about to be stored,
   * or kept in the browser for as long as there is no way to store them.
   */
  readonly state: 'saved' | 'saving' | 'kept'
  /** Everyone else who has the file open, each once, by name. */
  readonly others: readonly Person[]
  /** Where each page that has the file open is in it, for an editor to show. */
  readonly awareness: Awareness | null

  /**
   * Stores what is not stored yet.
   * @returns whether nothing is left to store, as also for a file that was discarded
   */
  settled(): Promise<boolean>
  /** As `settled`, and records a version in the file's history. */
  pin(): Promise<boolean>
  /** Takes over what was changed somewhere else, unless there are edits here. */
  refresh(): Promise<void>
  /** Follows the file to its new name. */
  renamed(name: string): void
  /** Lets go of the file. Nothing more is stored; edits that are kept stay so. */
  close(): void
  /** As `close`, but forgets the kept edits too. */
  discard(): void
}
