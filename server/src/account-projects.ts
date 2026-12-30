// The projects of an account, for administrators to look at (#920), and only that. It gives
// them no part in a project anywhere else, and what they look at is in the log.

import type { AccountProject } from '../../src/fs/admin'
import { isHiddenName, type FileEntry } from '../../src/fs/fs'
import type { FileName, Documents } from './documents'
import type { Log } from './event-log'
import type { Labs } from './labs'
import type { Shares } from './shares'
import type { FileStore, Projects } from './stores'

/** For how long after an entry in the log someone looks on at a project without another. */
const LOOK_MS = 60 * 60 * 1000

export class AccountProjects {
  /** When each look was last noted, by who looks at which project. */
  private readonly noted = new Map<string, number>()

  constructor(
    private readonly stores: {
      projects: Pick<Projects, 'find' | 'list'>
      shares: Pick<Shares, 'sharingOf'>
      labs: Pick<Labs, 'addTo'>
      files: Pick<FileStore, 'list' | 'names'>
      documents: Pick<Documents, 'read'>
      log: Pick<Log, 'note'>
    },
  ) {}

  /** @returns the projects that `ownerId` owns, the last changed first */
  async list(ownerId: string): Promise<AccountProject[]> {
    const { projects, labs, files, shares } = this.stores
    const own = (await projects.list(ownerId)).filter(({ role }) => role === 'owner')
    return Promise.all((await labs.addTo(own)).map(async (project) => ({
      ...project,
      files: (await files.names(project.id)).filter((name) => !isHiddenName(name)).length,
      // Without the links, which are all that it takes to get in.
      members: (await shares.sharingOf(project.id)).members,
    })))
  }

  /**
   * Notes that someone takes all files of `ownerId`, and so looks at all projects.
   * @returns the projects that have them
   */
  async takeAll(viewerId: string, ownerId: string): Promise<AccountProject[]> {
    const own = await this.list(ownerId)
    for (const { id } of own) this.noted.set(lookOf(viewerId, id), Date.now())
    await this.stores.log.note({ kind: 'took-files', actorId: viewerId, subjectId: ownerId })
    return own
  }

  /** @returns the files of a project, or undefined if `ownerId` has no such project */
  async filesOf(
    viewerId: string,
    ownerId: string,
    projectId: string,
  ): Promise<FileEntry[] | undefined> {
    return (await this.look(viewerId, ownerId, projectId))
      ? this.stores.files.list(projectId)
      : undefined
  }

  /** @returns what a file holds, or undefined if `ownerId` has no such file */
  async read(
    viewerId: string,
    ownerId: string,
    file: FileName,
  ): Promise<Uint8Array | undefined> {
    return (await this.look(viewerId, ownerId, file.projectId))
      ? this.stores.documents.read(file)
      : undefined
  }

  /** Notes that someone looks at a project. @returns false if `ownerId` has no such project */
  private async look(viewerId: string, ownerId: string, projectId: string): Promise<boolean> {
    const project = await this.stores.projects.find(ownerId, projectId)
    if (project?.role !== 'owner') return false
    const look = lookOf(viewerId, projectId)
    if (Date.now() - (this.noted.get(look) ?? 0) >= LOOK_MS) {
      // First, for whoever asks for several files at once.
      this.noted.set(look, Date.now())
      await this.stores.log.note(
        { kind: 'looked-at-project', actorId: viewerId, subjectId: ownerId, name: project.name })
    }
    return true
  }
}

const lookOf = (viewerId: string, projectId: string) => `${viewerId} ${projectId}`
