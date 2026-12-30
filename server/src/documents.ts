// The one owner of what a file of text holds (#902). While pages have a file open,
// that is its document in memory, and the database is up to two seconds behind.
// Otherwise it is what the database holds.
//
// The database always has the file as plain text too, so every other reader of it
// needs to know nothing of documents. Something else can also write it: an older
// server, or someone by hand. A document that finds its file changed takes that
// in as an edit.
//
// It does not know who is asking, nor how edits arrive: see `live.ts`.

import { randomUUID } from 'node:crypto'
import * as Y from 'yjs'

import { fingerprint } from '../../src/fs/fs'
import { addsNothing } from '../../src/history/policy'
import type { Access } from '../../src/fs/projects'
import type { Snapshot } from '../../src/history/history'
import { editTo, isDocumentName, normalise, textIn } from '../../src/live/text'
import { applyInTime } from './apply-in-time'
import {
  MAX_ACCOUNT_BYTES,
  MAX_FILES,
  MAX_PROJECTS,
  MIN_BYTES,
  type Usage,
} from './limits'
import {
  checksum,
  decodeText,
  encodeText,
  OnlyToView,
  ProjectGone,
  TooMuch,
  type DocumentStore,
  type FileStore,
  type HistoryStore,
  type LabStore,
  type NewProject,
  type ProjectEdit,
  type Projects,
  type RecordOutcome,
  type Refused,
  type Transfers,
} from './stores'
import { takeTurns } from './turns'

/** The most characters that a file may have when it is first edited live. */
export const MAX_NEW_LENGTH = 1_000_000

/**
 * The most that a document may have. It is more, since two people who each stay
 * within what their editor allows can go beyond that together.
 */
export const MAX_LENGTH = 2_000_000

/**
 * Longer parts of two texts are not compared. Repetitive ones take the longest: a
 * tenth of a second for these, in which the server does nothing else.
 */
const MAX_COMPARED = 20_000

/**
 * How large a document may get, with what was deleted from it, and in how many parts. Then
 * the file gets a new one, with nothing but its text. Ten hours of typing take 3.5 MB, in
 * 170,000 parts, and the longest text 6 MB. The database takes 16 MB, the text included.
 */
const MAX_STATE_BYTES = 8_000_000
export const MAX_PARTS = 300_000

/** How much of a document may wait to be stored: more than the longest paste. */
const MAX_UNSTORED_BYTES = 10_000_000

/**
 * The most files that can be copied at once, and bytes in them (#986). Nobody else can change
 * their owner's account until they are.
 */
const MAX_COPIED = 1000
const MAX_COPIED_BYTES = 100_000_000

/** How often to take in what something else keeps writing. */
const MAX_TRIES = 4

/** A file, by its project and what it is called there. */
export interface FileName {
  projectId: string
  name: string
}

/** What the database holds of a document. */
export interface Stored {
  /** Of every edit in it, as Yjs encodes that. */
  snapshot: Uint8Array
  /** Of its text. */
  fingerprint: string
}

/**
 * Why a document is over: its file was deleted, has another document or none, or is in
 * the project whose id follows by now. Edits that are not stored by then are left to the
 * pages that made them.
 */
export type Ended = 'gone' | 'replaced' | `moved:${string}`

/** Is told what happens to a document that it had loaded. */
export interface Watcher {
  onStored(stored: Stored): void
  onRenamed(name: string): void
  /** Its project has other files now, or other names for them. */
  onFilesChanged(): void
  /** What `userId` may do in its project has changed, or what anyone may if not given. */
  onAccessChanged(userId?: string): Promise<void>
  onEnded(why: Ended): void
}

/** Whether a store adds a version to the history, from no to yes. */
const VERSIONS = ['none', 'due', 'forced'] as const
type Version = (typeof VERSIONS)[number]

/** A document in memory. */
interface Loaded extends FileName {
  id: string
  document: Y.Doc
  watcher: Watcher
  /** The checksum of what the file held when it was last read or written here. */
  seen: string
  stored: Stored
  /** Counts the edits, to tell whether all of them are stored. */
  edits: number
  editsStored: number
  /** How much the edits since the last store take. */
  unstoredBytes: number
  /** Whether the file has a new document by now, as this one was too large. */
  isTooLarge: boolean
  /** The newest version in the history, or null if that is not known. */
  head: Snapshot | null
  /** The ids of who edited it since then. */
  authors: Set<string>
  /**
   * What it held when it was loaded or got its name, and when that was, until that is known
   * to be in the history. Text can get into a file without a version: a copy of another one
   * has none, nor has what was typed right before the server ended.
   */
  beganWith?: { contents: string; at: Date }
  /**
   * The last edit of each person that its lab was not told of (#904), by their ids. Always
   * empty for a file of a project that is in none.
   */
  unnoted: Map<string, { at: Date; place: string | null }>
  /** A store that was asked for and has not begun. */
  waiting?: { version: Version; isDone: Promise<void> }
}

/** What Yjs calls the origin of an edit, for one made by saving a whole file. */
class Saving {
  constructor(readonly author: string | undefined) {}
}

/** Why a document cannot be loaded, other than that something failed. */
export class DocumentEnded extends Error {
  constructor(readonly why: Ended) {
    super(`The document is ${why}`)
  }
}

export class Documents {
  private readonly loaded = new Map<string, Loaded>()

  /**
   * One thing at a time for the files of each project. Two stores of a document at
   * once would each take the other for something else that writes the file.
   */
  private readonly turn = takeTurns()

  /** One copy at a time for each person, since each keeps a connection to the database. */
  private readonly turnToCopy = takeTurns()

  /** The accounts whose files are being added up right now. */
  private readonly usages = new Map<string, Promise<Usage>>()

  constructor(
    private readonly stores: {
      projects: Pick<
        Projects, 'create' | 'addFiles' | 'remove' | 'roleOf' | 'infoOf' | 'usageOf'>
      files: Omit<FileStore, 'list'>
      documents: DocumentStore
      history: HistoryStore
      labs: Pick<LabStore, 'isInLab' | 'noteEdit' | 'removeUntouched'>
    },
  ) {}

  // ---------- whole files ----------

  /** @returns what the file holds, or undefined if there is none */
  async read(file: FileName): Promise<Uint8Array | undefined> {
    const open = await this.loadedOf(file)
    const bytes = await this.stores.files.read(file.projectId, file.name)
    if (open === undefined || bytes === undefined) return bytes
    // Until it is edited, the file is as it was, with the line breaks that it had. What
    // something else has written since is not in the document yet, and whoever saves
    // over it would add it a second time.
    const isAsLoaded = open.edits === 0 && checksum(bytes) === open.seen
    return isAsLoaded ? bytes : encodeText(textIn(open.document).toJSON())
  }

  /**
   * Saves a file, as `FileStore.write` does. If pages have it open, what differs
   * becomes an edit that they all see.
   * @param author the id of who saves it. This fails, as all that follows, if they may not
   *        edit the project any more when its turn comes.
   * @returns whether it was saved, which it then is in the database too
   * @throws ProjectGone
   * @throws OnlyToView
   * @throws TooMuch
   */
  write(
    file: FileName,
    bytes: Uint8Array,
    expected?: string,
    author?: string,
  ): Promise<boolean> {
    return this.turnToEdit(file.projectId, author, () =>
      this.writeNow(file, bytes, expected, author))
  }

  private async writeNow(
    file: FileName,
    bytes: Uint8Array,
    expected?: string,
    author?: string,
  ): Promise<boolean> {
    const { files } = this.stores
    const isNew = !(await files.exists(file.projectId, file.name))
    if (isNew) await this.checkCount(file.projectId, 1)
    // Text also becomes a version, while anything else only takes the place of what is there.
    const replaced = isNew || isDocumentName(file.name)
      ? 0
      : await files.sizeOf(file.projectId, [file.name])
    if (replaced === 0 || bytes.length > replaced) {
      await this.checkRoom(file.projectId, bytes.length - replaced)
    }
    const open = await this.loadedOf(file)
    if (open === undefined) {
      const isSaved = await files.write(file.projectId, file.name, bytes, expected)
      if (!isSaved) return false
      await this.note(file.projectId, author, { file: file.name, place: null })
      // Nobody has written anything yet if it is new and empty.
      if (!isNew || bytes.length > 0) await this.recordClosed(file, bytes, author)
      if (isNew) this.tellFilesChanged(file.projectId)
      return true
    }

    const contents = decode(bytes, MAX_LENGTH)
    // As it is when a save that failed only after its edit is tried again.
    const isThere =
      contents !== undefined && normalise(contents) === textIn(open.document).toJSON()
    if (expected !== undefined && !isThere && !(await this.isExpected(open, expected))) {
      return false
    }
    // Whoever saves without saying over what may not know what they replace.
    if (expected === undefined || contents === undefined) await this.keepVersion(open)
    if (contents === undefined) {
      await files.write(file.projectId, file.name, bytes)
      await this.note(file.projectId, author, { file: file.name, place: null })
      await this.stores.documents.drop(open.id)
      this.end(open, 'replaced')
      return true
    }
    open.document.transact(() => {
      editTo(textIn(open.document), contents, MAX_COMPARED)
    }, new Saving(author))
    // Also if only the line breaks differ, which are no edit of the text.
    open.edits++
    // The last page can have left during any of this, or the file have been replaced.
    // Then the edit went nowhere.
    return (await this.save(open)) || this.writeNow(file, bytes, expected, author)
  }

  /**
   * Adds what was just saved into a file that nobody has open to its history. Otherwise
   * whoever edits it next would be named for all of it (#994).
   */
  private async recordClosed(
    { projectId, name }: FileName,
    bytes: Uint8Array,
    author: string | undefined,
  ): Promise<void> {
    const contents = decode(bytes, MAX_LENGTH)
    if (contents === undefined) return
    try {
      await this.stores.history.record(
        projectId, name, normalise(contents), new Date(), true, author === undefined ? [] : [author])
    } catch (error) {
      // It is saved all the same, and whoever saved it would do that again.
      console.error(`Could not add a version of ${name}:`, error)
    }
  }

  /**
   * Adds a version of a file to its history, as `HistoryStore.record` does.
   * @param author the id of who asks for it
   * @throws TooMuch
   */
  record(
    file: FileName,
    contents: string,
    now: Date,
    isForced: boolean,
    author: string,
  ): Promise<RecordOutcome> {
    const { projectId, name } = file
    // As those that are not asked for have it.
    const text = normalise(contents)
    return this.turnToEdit(projectId, author, async () => {
      if (text.length > MAX_LENGTH) throw new TooMuch('That is too long for a version of a file')
      await this.checkRoom(projectId, text.length)
      const open = await this.loadedOf(file)
      if (open === undefined) {
        return this.stores.history.record(projectId, name, text, now, isForced, [author])
      }
      return this.recordOpen(open, text, now, isForced, author)
    })
  }

  /**
   * Renames a file, as `FileStore.rename` does. Pages that have it open keep it.
   * @param author the id of who does, as for `remove` and `addFiles`
   */
  rename(file: FileName, to: string, author?: string): Promise<boolean> {
    return this.turnToEdit(file.projectId, author, async () => {
      const open = await this.loadedOf(file)
      const replaced = await this.loadedOf({ ...file, name: to })
      // The version stays only if `file` has no history to bring along.
      if (replaced !== undefined) await this.save(replaced, 'forced')
      // Which `orAskAgain` lets go of if this fails, and with it of who has just edited it. One
      // that nobody has edited gets no history by this, which would replace that of `to`.
      if (open !== undefined) await this.save(open, open.edits > 0 ? 'forced' : 'none')
      const contents = open === undefined ? '' : textIn(open.document).toJSON()

      const isRenamed = await this.orAskAgain(
        [open, replaced], this.stores.files.rename(file.projectId, file.name, to))
      if (!isRenamed) return false
      await this.note(file.projectId, author)
      if (replaced !== undefined) this.end(replaced, 'gone')
      if (open !== undefined) {
        open.name = to
        open.head = null
        // The history of `to` can be another one, whose newest version is another text.
        open.beganWith = { contents, at: new Date() }
        open.watcher.onRenamed(to)
      }
      this.tellFilesChanged(file.projectId)
      return true
    })
  }

  /** Deletes a file, as `FileStore.remove` does, with its last text as a version. */
  remove(file: FileName, now: Date, author?: string): Promise<boolean> {
    return this.turnToEdit(file.projectId, author, async () => {
      const open = await this.loadedOf(file)
      if (open !== undefined) await this.save(open, 'forced')

      const isRemoved = await this.stores.files.remove(file.projectId, file.name, now)
      if (!isRemoved) return false
      await this.note(file.projectId, author)
      if (open !== undefined) this.end(open, 'gone')
      this.tellFilesChanged(file.projectId)
      return true
    })
  }

  /**
   * Deletes the history of a deleted file for good, which is the only way to make room in
   * Scratch (#989).
   * @param owner the id of who asks for it, who has to own the project
   * @returns whether there was one, and no such file
   */
  forget({ projectId, name }: FileName, owner: string): Promise<boolean> {
    return this.turn(projectId, async () => {
      const { projects, files, history } = this.stores
      if (await projects.roleOf(owner, projectId) !== 'owner') throw new ProjectGone()
      return !(await files.exists(projectId, name)) && history.forget(projectId, name)
    })
  }

  /**
   * Does `action` when nothing else is done to the files of a project, unless `author` lost
   * it while this waited (#993).
   */
  private turnToEdit<T>(
    projectId: string,
    author: string | undefined,
    action: () => Promise<T>,
  ): Promise<T> {
    return this.turn(projectId, async () => {
      await this.checkAccess(author, projectId, 'edit')
      return action()
    })
  }

  /**
   * @param userId who wants to view or edit a project, if anyone is said to
   * @throws ProjectGone if they have no part in it by now
   * @throws OnlyToView if they want to edit it
   */
  private async checkAccess(
    userId: string | undefined,
    projectId: string,
    wanted: Access,
  ): Promise<void> {
    if (userId === undefined) return
    const role = await this.stores.projects.roleOf(userId, projectId)
    if (role === undefined) throw new ProjectGone()
    if (role === 'view' && wanted === 'edit') throw new OnlyToView()
  }

  /** @returns whether nothing can be added to a project, as its owner's account is full */
  async isFull(projectId: string): Promise<boolean> {
    const project = await this.stores.projects.infoOf(projectId)
    if (project === undefined) return false
    return (await this.usageOf(project.ownerId)).bytes > MAX_ACCOUNT_BYTES
  }

  /**
   * Adds up what an account holds, once for all who ask at the same moment. It can take a
   * tenth of a second, and someone could ask for it in many places at once.
   */
  private usageOf(ownerId: string): Promise<Usage> {
    const asked = this.usages.get(ownerId)
    if (asked !== undefined) return asked
    const answer = this.stores.projects.usageOf(ownerId)
      .finally(() => { this.usages.delete(ownerId) })
    this.usages.set(ownerId, answer)
    return answer
  }

  /** @returns the id of whoever a project belongs to, whose account has to have room for it */
  private async ownerOf(projectId: string): Promise<string> {
    const project = await this.stores.projects.infoOf(projectId)
    if (project === undefined) throw new ProjectGone()
    return project.ownerId
  }

  /**
   * @throws TooMuch if there is no room for so many more bytes in a project. Several requests
   *         at once can go beyond the limit together, by what each may bring.
   */
  private async checkRoom(projectId: string, bytes: number): Promise<void> {
    await this.checkAccount(await this.ownerOf(projectId), bytes)
  }

  private async checkAccount(ownerId: string, bytes: number): Promise<void> {
    if ((await this.usageOf(ownerId)).bytes + bytes <= MAX_ACCOUNT_BYTES) return
    throw new TooMuch(
      `An account can hold ${MAX_ACCOUNT_BYTES / 1_000_000} MB, with every version of its ` +
        'files, and there is no room for this. Whoever owns the project can make room by ' +
        'deleting projects, or files and then their File History.')
  }

  /** @throws TooMuch if a project cannot have so many more files */
  private async checkCount(projectId: string, added: number): Promise<void> {
    if ((await this.stores.files.names(projectId)).length + added <= MAX_FILES) return
    throw new TooMuch(`A project can have at most ${MAX_FILES.toLocaleString('en')} files`)
  }

  // ---------- whole projects ----------

  /**
   * Makes a project, as `Projects.create` does. Its owner has to have a part in the one that
   * the files are from, unless it is a lab's: then they have followed its link.
   * @returns its id, or why it was not made
   * @throws ProjectGone
   * @throws TooMuch
   */
  async createProject(
    project: Omit<NewProject, 'id'>,
    files?: Transfers,
  ): Promise<{ id: string } | Refused> {
    const id = randomUUID()
    const { ownerId, labId } = project
    const { projects } = this.stores
    const create = async () => {
      if ((await this.usageOf(ownerId)).projects >= MAX_PROJECTS) {
        throw new TooMuch(
          `You can have at most ${MAX_PROJECTS} projects of your own, with those that you ` +
            'archived. Please delete some that you do not need any more.')
      }
      return projects.create({ ...project, id }, files)
    }
    const refused = files === undefined
      ? await create()
      : await this.transfer(id, files, ownerId, async (copied) => {
          if (labId === undefined) await this.checkAccess(ownerId, files.from, 'view')
          // Only one's own files can move, and that is how to make room in Scratch.
          if (copied > 0) await this.checkAccount(ownerId, copied)
          return create()
        })
    return refused ?? { id }
  }

  /**
   * Copies or moves files into a project, as `Projects.addFiles` does.
   * @throws TooMuch
   */
  addFiles(projectId: string, files: Transfers, author?: string): Promise<Refused | undefined> {
    return this.transfer(projectId, files, author, async (copied) => {
      await this.checkAccess(author, files.from, 'view')
      await this.checkAccess(author, projectId, 'edit')
      await this.checkCount(projectId, files.files.length)
      const isWithin = await this.ownerOf(files.from) === await this.ownerOf(projectId)
      if (copied > 0 || !isWithin) await this.checkRoom(projectId, copied)
      const refused = await this.stores.projects.addFiles(projectId, files)
      if (refused === undefined) await this.note(projectId, author)
      return refused
    })
  }

  /**
   * Has `work` copy or move files into the project `to`, with what was just typed. A copy
   * does not hold up the project that it is from, which one may only view (#986).
   * @param work is told how many bytes the copies take, or 0 if all files move
   */
  private transfer(
    to: string,
    { from, files }: Transfers,
    person: string | undefined,
    work: (copied: number) => Promise<Refused | undefined>,
  ): Promise<Refused | undefined> {
    const moved = files.filter(({ isMoved }) => isMoved)
    const copied = files.filter(({ isMoved }) => !isMoved).map(({ name }) => name)
    return this.turnToCopy(person ?? '', async () => {
      const copiedBytes = await this.stores.files.sizeOf(from, copied)
      if (copied.length > MAX_COPIED || copiedBytes > MAX_COPIED_BYTES) {
        throw new TooMuch('At most 1,000 files can be copied at once, and 100 MB of them')
      }
      await this.storeAllIn(from)
      return this.turnOfBoth(moved.length === 0 ? to : from, to, async () => {
        const moving: Loaded[] = []
        for (const { name } of moved) {
          const open = await this.loadedOf({ projectId: from, name })
          if (open === undefined) continue
          await this.save(open, 'forced')
          moving.push(open)
        }

        const refused = await this.orAskAgain(moving, work(copiedBytes + copied.length * MIN_BYTES))
        if (refused !== undefined) return refused
        for (const open of moving) this.end(open, `moved:${to}`)
        if (moved.length > 0) this.tellFilesChanged(from)
        this.tellFilesChanged(to)
        return undefined
      })
    })
  }

  /** Stores what was just typed into the files of a project. */
  private async storeAllIn(projectId: string): Promise<void> {
    const unstored = this.loadedIn(projectId).filter(({ id }) => !this.isStored(id))
    await Promise.all(unstored.map(({ id }) => this.store(id)))
  }

  /**
   * Deletes a project, as `Projects.remove` does.
   * @param owner who asks for it. It can have become someone else's while this waited, as
   *        that person's account was deleted.
   * @throws ProjectGone if it is not theirs any more
   */
  removeProject(projectId: string, owner?: string): Promise<boolean> {
    return this.removing(projectId, async () => {
      await this.checkAccess(owner, projectId, 'edit')
      return this.stores.projects.remove(projectId)
    })
  }

  /**
   * Deletes a project if nothing has happened in it, as `LabStore.removeUntouched` does. An
   * edit that arrives in the middle of that is left to its page, as for any project that
   * is deleted.
   */
  removeUntouched(projectId: string, userId: string): Promise<boolean> {
    return this.removing(projectId, async () => {
      // The database does not know yet of what was just typed. Asked only now, since that
      // may have been while this waited for its turn.
      const isEdited = this.loadedIn(projectId).some(({ unnoted }) => unnoted.size > 0)
      return !isEdited && this.stores.labs.removeUntouched(projectId, userId)
    })
  }

  private removing(projectId: string, remove: () => Promise<boolean>): Promise<boolean> {
    return this.turn(projectId, async () => {
      const isRemoved = await remove()
      if (isRemoved) for (const open of this.loadedIn(projectId)) this.end(open, 'gone')
      return isRemoved
    })
  }

  /** Has pages with files of a project open checked again: those of `userId`, or all. */
  async accessChanged(projectId: string, userId?: string): Promise<void> {
    await Promise.all(
      this.loadedIn(projectId).map(({ watcher }) => watcher.onAccessChanged(userId)))
  }

  /** Does `action` when nothing else is done to the files of either project. */
  private turnOfBoth<T>(one: string, other: string, action: () => Promise<T>): Promise<T> {
    // In the same order whoever asks, or two could wait for each other.
    const [first, second] = [one, other].sort()
    return first === second
      ? this.turn(first, action)
      : this.turn(first, () => this.turn(second, action))
  }

  // ---------- one document ----------

  /**
   * @returns the id of the file's document, made if it has none; why it cannot be
   *          edited as one; or undefined if there is no such file
   */
  async open(file: FileName): Promise<{ docId: string } | 'not-a-document' | undefined> {
    const { files, documents } = this.stores
    return this.turn(file.projectId, async () => {
      const bytes = await files.read(file.projectId, file.name)
      if (bytes === undefined) return undefined

      const existing = await documents.idOf(file.projectId, file.name)
      const isNew = existing === undefined
      const contents = decode(bytes, isNew ? MAX_NEW_LENGTH : MAX_LENGTH)
      if (contents === undefined || !isDocumentName(file.name)) return 'not-a-document'
      if (!isNew) return { docId: existing }

      const docId = await documents.create(
        file.projectId,
        file.name,
        randomUUID(),
        newState(contents),
      )
      return docId === undefined ? undefined : { docId }
    })
  }

  /** @returns the project with the document's file, or undefined if there is none */
  projectOf(docId: string): Promise<string | undefined> {
    return this.stores.documents.projectOf(docId)
  }

  /**
   * Brings a document into the empty `document`, which is what the file holds from
   * then on, until it is destroyed.
   * @param authorOf gives the id of who made an edit, by its origin in Yjs's terms
   * @throws DocumentEnded if there is no such document, or not any more
   */
  async load(
    docId: string,
    document: Y.Doc,
    watcher: Watcher,
    authorOf: (origin: unknown) => string | undefined = () => undefined,
  ): Promise<void> {
    const projectId = await this.projectOf(docId)
    if (projectId === undefined) throw new DocumentEnded('replaced')

    await this.turn(projectId, async () => {
      const { name, contents, state, ...found } = await this.readUpToDate(docId)
      // Its file was moved while this waited, and this is not the turn of that project.
      if (found.projectId !== projectId) throw new DocumentEnded(`moved:${found.projectId}`)
      Y.applyUpdate(document, state)
      const open: Loaded = {
        id: docId,
        projectId,
        name,
        document,
        watcher,
        seen: checksum(contents),
        stored: describe(document),
        edits: 0,
        editsStored: 0,
        unstoredBytes: 0,
        isTooLarge: false,
        head: null,
        authors: new Set(),
        beganWith: { contents: textIn(document).toJSON(), at: new Date() },
        unnoted: new Map(),
      }
      const madeBy = (origin: unknown) =>
        origin instanceof Saving ? origin.author : authorOf(origin)
      document.on('update', ({ length }: Uint8Array, origin: unknown) => {
        open.edits++
        open.unstoredBytes += length
        const author = madeBy(origin)
        if (author !== undefined) open.authors.add(author)
      })
      // Not for every project, since finding the place goes through all of the text.
      if (await this.stores.labs.isInLab(projectId)) {
        textIn(document).observe((event, { origin }) => {
          const author = madeBy(origin)
          if (author === undefined) return
          open.unnoted.set(author, { at: new Date(), place: placeOf(event) })
        })
      }
      document.on('destroy', () => {
        if (this.loaded.get(docId) === open) this.loaded.delete(docId)
      })
      this.loaded.set(docId, open)
    })
  }

  /**
   * Saves a document to the database. Does nothing for one that is over.
   * @param version 'due' adds a version to the history if it is time for one, 'forced'
   *        does unless nothing has changed since the last, and 'none' does not
   */
  async store(docId: string, version: Version = 'due'): Promise<void> {
    const open = this.loaded.get(docId)
    if (open === undefined) return
    // One that has not begun does this too, however often a page asks.
    const { waiting } = open
    if (waiting !== undefined) {
      if (VERSIONS.indexOf(version) > VERSIONS.indexOf(waiting.version)) waiting.version = version
      return waiting.isDone
    }
    const isDone = this.turn(open.projectId, async () => {
      const { version: asked = version } = open.waiting ?? {}
      open.waiting = undefined
      await this.save(open, asked)
    })
    open.waiting = { version, isDone }
    return isDone
  }

  /** @returns whether the database has every edit of a document, or it is not loaded */
  isStored(docId: string): boolean {
    const open = this.loaded.get(docId)
    return open === undefined || open.edits === open.editsStored
  }

  /** @returns whether the newest version of a file is known to be what its document holds */
  isKept(docId: string): boolean {
    const { head, document } = this.loaded.get(docId) ?? {}
    return document !== undefined && head?.contents === textIn(document).toJSON()
  }

  /** @returns whether a document may get an edit of so many bytes before it is stored */
  hasRoomFor(docId: string, bytes: number): boolean {
    const { unstoredBytes = 0 } = this.loaded.get(docId) ?? {}
    return unstoredBytes + bytes <= MAX_UNSTORED_BYTES
  }

  /**
   * Ends a document that is broken in memory. The pages that have it open load it again,
   * as it was last stored, and still have what they edited since.
   */
  letGo(docId: string): void {
    const open = this.loaded.get(docId)
    if (open !== undefined) this.end(open, 'replaced')
  }

  /** Stores a document that nobody edits any more, with a version if it was edited. */
  async leave(docId: string): Promise<void> {
    if (this.loaded.get(docId)?.edits !== 0) await this.store(docId, 'forced')
  }

  /** @returns the file's name and what is stored of it, or undefined if it is not loaded */
  statusOf(docId: string): { name: string; stored: Stored } | undefined {
    return this.loaded.get(docId)
  }

  // ---------- what follows is only done in a turn ----------

  /** @returns the document of a file, if that is loaded */
  private async loadedOf({ projectId, name }: FileName): Promise<Loaded | undefined> {
    if (this.loaded.size === 0) return undefined
    // Asked of the database, for which `a.scm` and `a.scm ` are the same file.
    const docId = await this.stores.documents.idOf(projectId, name)
    return docId === undefined ? undefined : this.loaded.get(docId)
  }

  /** @returns the documents of a project that are loaded */
  private loadedIn(projectId: string): Loaded[] {
    return [...this.loaded.values()].filter((open) => open.projectId === projectId)
  }

  private tellFilesChanged(projectId: string): void {
    for (const { watcher } of this.loadedIn(projectId)) watcher.onFilesChanged()
  }

  private end(open: Loaded, why: Ended): void {
    this.loaded.delete(open.id)
    open.watcher.onEnded(why)
  }

  /**
   * Waits for `work`, which gives documents another name or project. The database can
   * have done it even if this fails. So then their pages have to ask where they are.
   */
  private async orAskAgain<T>(affected: (Loaded | undefined)[], work: Promise<T>): Promise<T> {
    try {
      return await work
    } catch (error) {
      for (const open of affected) if (open !== undefined) this.end(open, 'replaced')
      throw error
    }
  }

  /**
   * @returns whether whoever saves over text with the fingerprint `expected` knows
   *          what the document holds. They do too if they last read it from a file
   *          with Windows line breaks, and all that has changed since is those.
   */
  private async isExpected(open: Loaded, expected: string): Promise<boolean> {
    const current = textIn(open.document).toJSON()
    if (fingerprint(current) === expected) return true
    const bytes = await this.stores.files.read(open.projectId, open.name)
    const contents = bytes && decodeText(bytes)
    return (
      contents !== undefined &&
      fingerprint(contents) === expected &&
      normalise(contents) === current
    )
  }

  /** @returns false if the document is over, and nothing was saved */
  private async save(open: Loaded, version: Version = 'due'): Promise<boolean> {
    if (this.loaded.get(open.id) !== open) return false
    const isEdited = open.edits !== open.editsStored
    if (isEdited && !(await this.saveText(open))) {
      this.end(open, 'replaced')
      return false
    }
    await this.noteEdits(open)
    const isFull = isEdited && await this.isFull(open.projectId)
    // It can have been let go of meanwhile, and what it holds then is nobody's text.
    if (this.loaded.get(open.id) !== open) return false
    // Once the account is full, it only opens to view. What was typed until then is stored.
    if (open.isTooLarge || isFull) {
      // Who edited it would be forgotten with it.
      await this.addVersion(open, 'forced').finally(() => { this.end(open, 'replaced') })
      return true
    }
    if (version !== 'none') await this.addVersion(open, version)
    return this.loaded.get(open.id) === open
  }

  /**
   * Adds what the document holds to the history, before all of it is replaced.
   * @throws Error if pages go on editing it
   */
  private async keepVersion(open: Loaded): Promise<void> {
    for (let tries = 1; tries <= MAX_TRIES; tries++) {
      const { edits } = open
      await this.save(open, 'forced')
      // Or what was typed meanwhile would be neither in the history nor in the file.
      if (open.edits === edits) return
    }
    throw new Error(`Document ${open.id} was edited each time that it was kept`)
  }

  /**
   * Reads a document, with what something else wrote to its file as an edit. That
   * is stored before anyone sees it: if the server ended first, it would make the
   * same edit again the next time, and Yjs would take that for another one.
   * @throws DocumentEnded if either cannot be read any more
   */
  private async readUpToDate(docId: string) {
    const { documents } = this.stores
    for (let tries = 1; tries <= MAX_TRIES; tries++) {
      const found = await documents.read(docId)
      const revived = found && revive(found.state, found.contents)
      if (found === undefined || revived === undefined) {
        await documents.drop(docId)
        throw new DocumentEnded('replaced')
      }
      const { projectId, name } = found
      const state = Y.encodeStateAsUpdate(revived.document)
      if (!revived.wasBehind) return { projectId, name, contents: found.contents, state }

      console.warn(`Document ${docId} was behind its file`)
      const contents = encodeText(textIn(revived.document).toJSON())
      if (await documents.save(docId, contents, state, checksum(found.contents))) {
        return { projectId, name, contents, state }
      }
      // Written again meanwhile. The edit above was for what it held before that, so
      // it must not be made as well as the next.
    }
    throw new Error(`The file of document ${docId} changed each time that it was read`)
  }

  /** Tells the lab of a document's project who has edited it. */
  private async noteEdits({ projectId, name, unnoted }: Loaded): Promise<void> {
    for (const [author, edit] of [...unnoted]) {
      const isNoted = await this.note(projectId, author, { file: name, place: edit.place }, edit.at)
      // Unless they have edited it again meanwhile. What fails is tried with the next store.
      if (isNoted && unnoted.get(author) === edit) unnoted.delete(author)
    }
  }

  /**
   * Tells the lab of a project, if it is in one, that `author` has changed something in it.
   * @returns false if that failed. What was changed is stored all the same.
   */
  private async note(
    projectId: string,
    author: string | undefined,
    where?: ProjectEdit['where'],
    at = new Date(),
  ): Promise<boolean> {
    if (author === undefined) return true
    try {
      await this.stores.labs.noteEdit({ projectId, userId: author, at, where })
      return true
    } catch (error) {
      console.error('Could not note an edit:', error)
      return false
    }
  }

  /** @returns false if the document is over */
  private async saveText(open: Loaded): Promise<boolean> {
    const { documents } = this.stores
    /** What something else wrote to the file, as an edit. */
    let foreign: Uint8Array | undefined
    // Noted as seen only once `foreign` is in the document, or a later try would
    // write over it.
    let expected = open.seen

    for (let tries = 1; tries <= MAX_TRIES; tries++) {
      if (this.loaded.get(open.id) !== open) return false
      // All of this at once, since edits arrive during each wait.
      const { edits, unstoredBytes } = open
      const document = foreign ? copyWith(open.document, foreign) : open.document
      const text = textIn(document).toJSON()
      const contents = encodeText(text)
      const state = Y.encodeStateAsUpdate(document)
      const stored = describe(document)

      const isTooLarge = state.length > MAX_STATE_BYTES || partsOf(document) > MAX_PARTS
      const isSaved = isTooLarge
        ? await documents.save(open.id, contents, newState(text), expected, randomUUID())
        : await documents.save(open.id, contents, state, expected)
      if (isSaved) {
        open.isTooLarge = isTooLarge
        open.unstoredBytes -= unstoredBytes
        open.seen = checksum(contents)
        open.stored = stored
        open.editsStored = edits
        // Only now that it is stored, for the same reason as when loading.
        if (foreign) Y.applyUpdate(open.document, foreign)
        open.watcher.onStored(stored)
        return true
      }

      const found = await documents.read(open.id)
      const revived = found && revive(found.state, found.contents)
      if (found === undefined || revived === undefined) {
        await documents.drop(open.id)
        return false
      }
      console.warn(`The file of document ${open.id} was written by something else`)
      foreign = Y.encodeStateAsUpdate(revived.document)
      expected = checksum(found.contents)
    }
    throw new Error(`The file of document ${open.id} changed each time that it was stored`)
  }

  /** Adds a version to the history if it is time for one, or ends what has none any more. */
  private async addVersion(open: Loaded, version: 'due' | 'forced'): Promise<void> {
    const contents = textIn(open.document).toJSON()
    const now = new Date()
    const isForced = version === 'forced'
    // Asked here first, to save asking the database after every pause in the typing.
    const isDue = open.edits > 0 && !addsNothing(open.head, contents, now, false)
    if (!isForced && !isDue) return
    try {
      await this.recordOpen(open, contents, now, isForced)
    } catch (error) {
      if (error instanceof ProjectGone) {
        this.end(open, 'replaced')
        return
      }
      if (isForced) throw error
      // The text is stored, and the next store tries this again.
      console.error(`Could not add a version of ${open.name}:`, error)
    }
  }

  /**
   * Adds what a document began with to the history, if that is not its newest version.
   * Nobody is named for it, or it would be whoever edits it next (#994).
   */
  private async recordBeginning(open: Loaded): Promise<void> {
    const { projectId, name, beganWith } = open
    if (beganWith === undefined) return
    const { history } = this.stores
    const { contents, at } = beganWith
    // Nobody has written anything yet if it is new and empty.
    if (contents !== '' || (await history.index(projectId, name)).snapshots.length > 0) {
      await history.record(projectId, name, contents, at, true)
    }
    open.beganWith = undefined
  }

  /**
   * Adds `contents` to the history as a version by those who edited it since the last.
   * @param asking the id of who asks for it. It is by them if nobody is known to have edited
   *        it, or if `contents` are not what the document holds: they can be anything then.
   */
  private async recordOpen(
    open: Loaded,
    contents: string,
    now: Date,
    isForced: boolean,
    asking?: string,
  ): Promise<RecordOutcome> {
    const { projectId, name, authors } = open
    const isAll = contents === textIn(open.document).toJSON()
    // Whoever types from here on is for the next one.
    open.authors = new Set()
    let isKept = false
    const isByAsking = asking !== undefined && (!isAll || authors.size === 0)
    try {
      await this.recordBeginning(open)
      const outcome = await this.stores.history.record(
        projectId, name, contents, now, isForced, isByAsking ? [asking] : authors)
      open.head = outcome.head
      isKept = isAll && outcome.head?.contents === contents
      return outcome
    } finally {
      if (!isKept) for (const author of authors) open.authors.add(author)
    }
  }
}

/** @returns the text of a file, or undefined if it cannot be edited as one */
export function decode(bytes: Uint8Array, maxLength: number): string | undefined {
  try {
    const contents = new TextDecoder('utf-8', { fatal: true }).decode(bytes)
    return contents.length > maxLength ? undefined : contents
  } catch {
    return undefined
  }
}

/** @returns what the database keeps of a new document that holds `contents` */
export function newState(contents: string): Uint8Array {
  const document = new Y.Doc()
  textIn(document).insert(0, normalise(contents))
  return Y.encodeStateAsUpdate(document)
}

/**
 * @returns the document with `state`, holding the text of its file, and whether
 *          that took an edit; or undefined if either cannot be read any more
 */
export function revive(state: Uint8Array, bytes: Uint8Array) {
  const contents = decode(bytes, MAX_LENGTH)
  if (contents === undefined) return undefined

  const document = new Y.Doc()
  try {
    applyInTime(document, state)
  } catch (error) {
    console.error('Could not read a document:', error)
    return undefined
  }
  const text = textIn(document)
  // As it would be read from the file, which drops a byte order mark.
  const known = decode(encodeText(text.toJSON()), Infinity)
  const wasBehind = known !== normalise(contents)
  if (wasBehind) editTo(text, contents, MAX_COMPARED)
  return { document, wasBehind }
}

/**
 * @returns where an edit left off, after what was put in or taken out last in the text, as
 *          `Group` has it; or null if nothing of it is left to see
 */
function placeOf({ delta, target }: Y.YTextEvent): string | null {
  let index = 0
  let end: number | null = null
  for (const { retain, insert } of delta) {
    index += retain ?? (typeof insert === 'string' ? insert.length : 0)
    if (retain === undefined) end = index
  }
  // Tied to the character before it (-1), which is the one that was typed.
  return end === null
    ? null
    : JSON.stringify(Y.createRelativePositionFromTypeIndex(target, end, -1))
}

/** @returns in how many parts Yjs keeps `document` */
export const partsOf = ({ store }: Y.Doc) =>
  [...store.clients.values()].reduce((count, { length }) => count + length, 0)

/** @returns about how many milliseconds the server works to load `document`, and to store it */
export function workOn(document: Y.Doc) {
  const [parts, length] = [partsOf(document), textIn(document).length]
  return { toLoad: parts / 600 + length / 25_000, toStore: parts / 4000 + length / 25_000 }
}

/** The most that takes to load, as documents have at most so many parts, and so long a text. */
export const MAX_TO_LOAD = MAX_PARTS / 600 + MAX_LENGTH / 25_000

/** @returns a copy of `document` that also has the edits in `update` */
function copyWith(document: Y.Doc, update: Uint8Array): Y.Doc {
  const copy = new Y.Doc()
  Y.applyUpdate(copy, Y.encodeStateAsUpdate(document))
  Y.applyUpdate(copy, update)
  return copy
}

function describe(document: Y.Doc): Stored {
  return {
    snapshot: Y.encodeSnapshot(Y.snapshot(document)),
    fingerprint: fingerprint(textIn(document).toJSON()),
  }
}
