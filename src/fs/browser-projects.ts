import { historyFilename } from '../history/flat-file'
import type { Backend, OpenProject } from './backend'
import { isHiddenName, type FS } from './fs'
import { localBackend } from '.'
import { OPFSFileSystem } from './opfs'
import { ABOUT_FILE, PROJECTS_DIRECTORY, UNNAMED_PROJECT } from './opfs-names'
import type { ProjectEntry, ProjectFiles, Projects } from './projects'

/** The id of the browser's Scratch project. Those of an account are never called so. */
export const BROWSER_SCRATCH = 'scratch'

interface About {
  name: string
  /** Missing if the file is, as after a crash while the project was made. */
  createdAt?: string
  isArchived: boolean
  offer?: Offer
}

/** What became of the offer to copy a project into an account. */
export interface Offer {
  /** Whether it was answered, and the copy is complete if one was wanted. */
  isSettled: boolean
  /** Until then, the copy that was begun, if one was. */
  copy?: { account: string; project: string }
}

/**
 * The projects in the browser's own storage (#903), for whoever is not signed in.
 *
 * Scratch is the root of that storage, where all files were before there were projects.
 * The others have a directory each, laid out in the same way. There is no list of them
 * that could disagree with the directories.
 */
export class BrowserProjects implements Projects {
  async list(): Promise<ProjectEntry[]> {
    const entries = [BROWSER_SCRATCH, ...(await this.ids())].map((id) => this.entryOf(id))
    return (await Promise.all(entries))
      .sort((a, b) => b.changedAt.localeCompare(a.changedAt))
  }

  async find(id: string): Promise<ProjectEntry | undefined> {
    return (await this.isThere(id)) ? this.entryOf(id) : undefined
  }

  private async entryOf(id: string): Promise<ProjectEntry> {
    const { fs, about } = await this.load(id)
    const { createdAt, isArchived } = about
    const saved = [...(await fs.lastSaved())]
      .filter(([file]) => !isHiddenName(file))
      .map(([, time]) => time.toISOString())
    const times = createdAt === undefined ? saved : [...saved, createdAt]
    return {
      ...opened(id, about),
      isArchived,
      changedAt: times.sort().at(-1) ?? new Date().toISOString(),
    }
  }

  async create(name: string, files?: ProjectFiles): Promise<string> {
    const id = crypto.randomUUID()
    const fs = await OPFSFileSystem.create([PROJECTS_DIRECTORY, id], { create: true })
    try {
      if (files !== undefined) await this.transfer(fs, files)
      // Last, so that a copy that breaks off as the page closes has no name, and does not
      // look whole.
      await writeAbout(fs, { name, createdAt: new Date().toISOString(), isArchived: false })
    } catch (e) {
      await this.remove(id)
      throw e
    }
    return id
  }

  async copyFiles(id: string, files: Omit<ProjectFiles, 'move'>): Promise<void> {
    await this.transfer((await this.known(id)).fs, files)
  }

  rename(id: string, name: string): Promise<void> {
    return this.change(id, { name })
  }

  setArchived(id: string, isArchived: boolean): Promise<void> {
    return this.change(id, { isArchived })
  }

  /** @returns what became of the offer to copy the project `id`, if it was made */
  async offerOf(id: string): Promise<Offer | undefined> {
    return (await this.known(id)).about.offer
  }

  setOffer(id: string, offer: Offer): Promise<void> {
    return this.change(id, { offer })
  }

  async remove(id: string): Promise<void> {
    refuseScratch(id)
    await this.known(id)
    await (await OPFSFileSystem.create([PROJECTS_DIRECTORY])).deleteDirectory(id)
  }

  async open(id: string): Promise<Backend | undefined> {
    return (await this.isThere(id)) ? this.backendOf(id) : undefined
  }

  openScratch(): Promise<Backend> {
    return this.backendOf(BROWSER_SCRATCH)
  }

  private async backendOf(id: string): Promise<Backend> {
    const { fs, about } = await this.load(id)
    return localBackend(fs, opened(id, about))
  }

  /** @returns the ids of all projects but Scratch */
  private async ids(): Promise<string[]> {
    const root = await OPFSFileSystem.create()
    const isThere = (await root.getDirectories()).includes(PROJECTS_DIRECTORY)
    return isThere ? (await OPFSFileSystem.create([PROJECTS_DIRECTORY])).getDirectories() : []
  }

  private async isThere(id: string): Promise<boolean> {
    return id === BROWSER_SCRATCH || (await this.ids()).includes(id)
  }

  private async load(id: string): Promise<{ fs: OPFSFileSystem; about: About }> {
    if (id === BROWSER_SCRATCH) {
      return { fs: await OPFSFileSystem.create(), about: { name: 'Scratch', isArchived: false } }
    }
    const fs = await OPFSFileSystem.create([PROJECTS_DIRECTORY, id])
    return { fs, about: await readAbout(fs) }
  }

  /** As `load`, for an id that may be wrong. */
  private async known(id: string) {
    if (await this.isThere(id)) return this.load(id)
    throw new Error(`No such project: ${id}`)
  }

  private async change(id: string, changes: Partial<About>): Promise<void> {
    refuseScratch(id)
    const { fs, about } = await this.known(id)
    await writeAbout(fs, { ...about, ...changes })
  }

  /** Copies files into `target`, and moves one, as `create` and `copyFiles` describe. */
  private async transfer(
    target: FS,
    { project, folder, names, move }: ProjectFiles,
  ): Promise<void> {
    const { fs: source } = await this.known(project)
    const prefix = folder === '' ? '' : `${folder}/`
    const nameThere = (name: string) =>
      name.startsWith(prefix) ? name.slice(prefix.length) : name

    const copies = names.map((name) => [name, nameThere(name)])
    const moves = move === undefined ? [] : [[move, nameThere(move)]]
    if (move !== undefined && (await source.fileExists(historyFilename(move)))) {
      moves.push([historyFilename(move), historyFilename(nameThere(move))])
    }

    const made: string[] = []
    try {
      for (const [from, to] of [...copies, ...moves]) {
        if (!(await source.fileExists(from))) throw new Error(`No such file: ${from}`)
        if (await target.fileExists(to)) throw new Error(`There is a file called ${to} already`)
        made.push(to)
        await target.saveBytes(to, await source.loadBytes(from))
      }
    } catch (e) {
      for (const name of made) await target.deleteFile(name).catch(() => undefined)
      throw e
    }
    // Only now. If the page closes in between, the file is in both projects, and so it is
    // if this fails, as while its history is being written: undoing what is done would
    // delete the only copy.
    for (const [from] of moves) await source.deleteFile(from).catch(() => undefined)
  }
}

/** @returns the project `id`, which is only for whoever uses this browser */
function opened(id: string, { name }: About): OpenProject {
  return {
    id, name, owner: 'You', role: 'owner', others: [], isScratch: id === BROWSER_SCRATCH,
  }
}

function refuseScratch(id: string): void {
  if (id === BROWSER_SCRATCH) throw new Error('That cannot be done to a Scratch project')
}

async function readAbout(fs: FS): Promise<About> {
  const unknown = { name: UNNAMED_PROJECT, isArchived: false }
  try {
    return { ...unknown, ...(JSON.parse(await fs.loadFile(ABOUT_FILE)) as About) }
  } catch {
    return unknown
  }
}

function writeAbout(fs: FS, about: About): Promise<void> {
  return fs.saveFile(ABOUT_FILE, JSON.stringify(about))
}
