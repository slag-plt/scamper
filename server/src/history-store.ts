// Values from src/history/policy.ts, the second module (with src/fs/fs.ts)
// designated as shared. Applying the same predicate on both sides is the point:
// the client uses it to avoid asking, the server to decide authoritatively.
import { addsNothing, MAX_SNAPSHOTS_ON_SERVER } from '../../src/history/policy'
import { isHiddenName } from '../../src/fs/fs'
import type {
  HistoryFile,
  HistoryIndex,
  Snapshot,
  SnapshotRef,
} from '../../src/history/history'
import { encodeText, ProjectGone, type HistoryStore, type RecordOutcome } from './stores'

/**
 * Save history in memory, per project.
 *
 * Mirrors the row shape `MariaDbHistoryStore` uses -- histories keyed by
 * filename with a deletion mark, each holding snapshots newest-first -- so the
 * tests that drive the route layer against it are testing the same behaviour
 * the database gives. In particular, listing and indexing never touch contents,
 * because the queries they stand in for do not either.
 */

interface StoredSnapshot {
  id: number
  takenAt: string
  contents: string
  /** The ids of who edited the file since the one before. */
  authors: string[]
}

interface StoredHistory {
  /** Newest first, mirroring the index the database reads them back through. */
  snapshots: StoredSnapshot[]
  deletedAt?: string
}

export class MemoryHistoryStore implements HistoryStore {
  /** By project, and then by filename. A project has an entry for as long as it is there. */
  readonly projects = new Map<string, Map<string, StoredHistory>>()

  /** Stands in for the table's auto-increment column. */
  private nextId = 1

  list(projectId: string): Promise<HistoryFile[]> {
    const files = [...this.historiesOf(projectId).entries()]
      .filter(([, history]) => history.snapshots.length > 0)
      .map(([filename, history]) =>
        history.deletedAt === undefined
          ? { filename }
          : { filename, deletedAt: history.deletedAt },
      )

    return Promise.resolve(
      files.sort((a, b) => a.filename.localeCompare(b.filename)),
    )
  }

  index(projectId: string, filename: string): Promise<HistoryIndex> {
    const history = this.historiesOf(projectId).get(filename)
    if (history === undefined) return Promise.resolve({ snapshots: [] })

    const snapshots: SnapshotRef[] = history.snapshots.map((snapshot) => ({
      id: snapshot.id.toString(),
      time: snapshot.takenAt,
      // There are no accounts here to have other names.
      authors: snapshot.authors.map((id) => ({ id, name: id })),
    }))

    return Promise.resolve(
      history.deletedAt === undefined
        ? { snapshots }
        : { snapshots, deletedAt: history.deletedAt },
    )
  }

  read(projectId: string, filename: string, id: string): Promise<string | null> {
    const found = this.historiesOf(projectId)
      .get(filename)
      ?.snapshots.find((snapshot) => snapshot.id.toString() === id)

    return Promise.resolve(found?.contents ?? null)
  }

  has(projectId: string, filename: string, contents: string): Promise<boolean> {
    const history = this.historiesOf(projectId).get(filename)
    return Promise.resolve(
      history?.snapshots.some((snapshot) => snapshot.contents === contents) ?? false,
    )
  }

  record(
    projectId: string,
    filename: string,
    contents: string,
    now: Date,
    force: boolean,
    authors: Iterable<string> = [],
  ): Promise<RecordOutcome> {
    // No history of the IDE's own state, matching the flat-file backend.
    if (isHiddenName(filename)) {
      return Promise.resolve({ recorded: false, head: null })
    }

    const histories = this.projects.get(projectId)
    if (histories === undefined) return Promise.reject(new ProjectGone())
    const history = histories.get(filename) ?? { snapshots: [] }
    const head =
      history.snapshots.length === 0
        ? null
        : {
            time: history.snapshots[0].takenAt,
            contents: history.snapshots[0].contents,
          }

    if (addsNothing(head, contents, now, force)) {
      // A skipped save still clears a deletion mark: the file is plainly back,
      // and nothing else would clear it.
      if (history.deletedAt !== undefined) {
        delete history.deletedAt
        histories.set(filename, history)
      }
      return Promise.resolve({ recorded: false, head: headOf(history) })
    }

    const snapshot: StoredSnapshot = {
      id: this.nextId++,
      takenAt: now.toISOString(),
      contents,
      authors: [...new Set(authors)].sort(),
    }
    // One insert plus a trim, rather than rewriting every snapshot -- the
    // reason a row-per-snapshot store exists.
    history.snapshots = [snapshot, ...history.snapshots].slice(0, MAX_SNAPSHOTS_ON_SERVER)
    delete history.deletedAt
    histories.set(filename, history)

    return Promise.resolve({ recorded: true, head: headOf(history) })
  }

  forget(projectId: string, filename: string): Promise<boolean> {
    return Promise.resolve(this.historiesOf(projectId).delete(filename))
  }

  /** @returns the size of every version in a project */
  sizesIn(projectId: string): number[] {
    return [...this.historiesOf(projectId).values()].flatMap(({ snapshots }) =>
      snapshots.map(({ contents }) => encodeText(contents).length))
  }

  /** Moves `from`'s history onto `to`, as `FileStore.rename` describes. */
  rename(projectId: string, from: string, to: string): void {
    if (isHiddenName(from) || isHiddenName(to)) return

    const histories = this.historiesOf(projectId)
    const history = histories.get(from)
    if (history === undefined) return

    histories.delete(from)
    histories.set(to, history)
  }

  /** Moves a history into another project, as `Projects.addFiles` describes. */
  move(from: string, name: string, to: string, as: string): void {
    const history = this.historiesOf(from).get(name)
    if (history === undefined) return

    this.historiesOf(from).delete(name)
    this.historiesOf(to).set(as, history)
  }

  /** Marks a file's history deleted, as `FileStore.remove` describes. */
  markDeleted(projectId: string, filename: string, now: Date): void {
    const history = this.historiesOf(projectId).get(filename)
    if (history !== undefined && history.snapshots.length > 0) {
      history.deletedAt = now.toISOString()
    }
  }

  /** @returns `projectId`'s histories, by filename, which are none if it is gone */
  private historiesOf(projectId: string): Map<string, StoredHistory> {
    return this.projects.get(projectId) ?? new Map<string, StoredHistory>()
  }
}

/** @returns the newest snapshot of `history`, with contents. */
function headOf(history: StoredHistory): Snapshot | null {
  if (history.snapshots.length === 0) return null
  const head = history.snapshots[0]
  return { id: head.id.toString(), time: head.takenAt, contents: head.contents }
}
