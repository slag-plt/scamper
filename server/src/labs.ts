// Labs (#904): a link that gives each student a project of their own, and the instructors
// who see those. Changes of who does are made here, so that nobody keeps a file open that
// they may not. What `admin.ts` changes takes effect within a beat of the live channel.

import { randomUUID } from 'node:crypto'

import type { Instructor, LabDetail, LabEntry, LabInvitation } from '../../src/fs/labs'
import type { ProjectEntry } from '../../src/fs/projects'
import type { Documents } from './documents'
import { newSecret } from './shares'
import type { FileStore, LabStore, Transfers } from './stores'

/** How often to try to start a project, if others get in the way. */
const MAX_TRIES = 3

export class Labs {
  constructor(
    private readonly store: LabStore,
    private readonly files: Pick<FileStore, 'list'>,
    private readonly documents: Pick<Documents, 'createProject' | 'accessChanged'>,
  ) {}

  isInstructor(userId: string): Promise<boolean> {
    return this.store.isInstructor(userId)
  }

  /** @returns the labs that `userId` runs, the newest first */
  list(userId: string): Promise<LabEntry[]> {
    return this.store.list(userId)
  }

  /** @returns a lab as `userId` sees it, or undefined if they do not run it */
  find(userId: string, id: string): Promise<LabEntry | undefined> {
    return this.store.find(userId, id)
  }

  /** @returns whether `userId` runs a lab that a project is in */
  mayWatch(userId: string, id: string, projectId: string): Promise<boolean> {
    return this.store.mayWatch(userId, id, projectId)
  }

  async describe(lab: LabEntry): Promise<LabDetail> {
    const [staff, groups] =
      await Promise.all([this.store.staffOf(lab.id), this.store.groupsOf(lab.id)])
    return { lab, staff, groups, now: new Date().toISOString() }
  }

  /**
   * Makes a lab, with a link.
   * @param starterId a project of `ownerId`'s, or null for none
   * @returns undefined if they are no instructor, or if it cannot start with that project
   */
  async create(
    ownerId: string,
    name: string,
    starterId: string | null,
  ): Promise<LabEntry | undefined> {
    const id = randomUUID()
    const lab = { id, ownerId, name, starterId, token: newSecret() }
    return (await this.store.create(lab)) ? this.find(ownerId, id) : undefined
  }

  // ---------- for a lab's owner ----------

  rename(id: string, name: string): Promise<void> {
    return this.change(id, () => this.store.rename(id, name))
  }

  /** @returns false if `starterId` is no project that the lab can start from */
  setStarter(id: string, starterId: string | null): Promise<boolean> {
    return this.store.setStarter(id, starterId)
  }

  /** Makes a new link to a lab, which ends the one before. */
  renewLink(id: string): Promise<void> {
    return this.store.setLink(id, newSecret())
  }

  /** Has nobody else start. Those who have keep their projects, which stay in the lab. */
  endLink(id: string): Promise<void> {
    return this.store.setLink(id, null)
  }

  /** Deletes a lab. Its projects stay, and are like any other from then on. */
  remove(id: string): Promise<void> {
    return this.change(id, () => this.store.remove(id))
  }

  /** @returns the lab's staff then, or undefined if no other instructor has that address */
  async addStaff(id: string, email: string): Promise<Instructor[] | undefined> {
    // As when signing in.
    const address = email.trim().normalize('NFC').toLowerCase()
    const isAdded = await this.change(id, () => this.store.addStaff(id, address))
    return isAdded ? this.store.staffOf(id) : undefined
  }

  removeStaff(id: string, userId: string): Promise<void> {
    return this.change(id, () => this.store.removeStaff(id, userId))
  }

  /** Changes a lab, and has that take effect on the open pages of its projects. */
  private async change<T>(id: string, action: () => Promise<T>): Promise<T> {
    // Asked for first, since a lab that is deleted has none.
    const projects = await this.store.projectsOf(id)
    try {
      return await action()
    } finally {
      // Also if it failed: it is made all the same if only the answer was lost.
      await Promise.all(projects.map((project) => this.documents.accessChanged(project)))
    }
  }

  // ---------- for students ----------

  /** @returns what the link `token` leads `userId` to, or undefined for nothing */
  async invitation(userId: string, token: string): Promise<LabInvitation | undefined> {
    return (await this.store.linked(userId, token))?.invitation
  }

  /**
   * Makes a project for `userId` from the lab that the link `token` leads to, with the
   * files of its starter as they are now.
   * @returns that project, or the one that they started before; undefined if the link
   *          leads nowhere
   */
  async start(userId: string, token: string): Promise<{ id: string } | undefined> {
    let problem: unknown
    for (let tries = 0; ; tries++) {
      // After a problem too: another tab may have started it, or the lab may be gone.
      const lab = await this.store.linked(userId, token)
      if (lab === undefined) return undefined
      const { name, started } = lab.invitation
      if (started !== undefined) return { id: started.id }
      if (tries === MAX_TRIES) throw problem
      try {
        const project = { ownerId: userId, name, labId: lab.id }
        const made = await this.documents.createProject(project, await this.filesOf(lab.starterId))
        if ('id' in made) return made
        // The instructor has just renamed or deleted a file.
        problem = new Error('The files of the lab keep changing')
      } catch (error) {
        problem = error
      }
    }
  }

  /** @returns all that is in the project `from`, or undefined if there is none */
  private async filesOf(from: string | null): Promise<Transfers | undefined> {
    if (from === null) return undefined
    const files = await this.files.list(from)
    return { from, files: files.map(({ name }) => ({ name, as: name, isMoved: false })) }
  }

  // ---------- for those who have a project of one ----------

  /** @returns `projects`, each with the lab that it is in */
  async addTo(projects: ProjectEntry[]): Promise<ProjectEntry[]> {
    const labs = await this.store.labsOf(projects.map(({ id }) => id))
    return projects.map((project) => ({ ...project, lab: labs.get(project.id) }))
  }

  /**
   * Takes a project out of its lab, whose instructors do not see it any more then.
   * @returns false if students can still start from that lab, and it stays in
   */
  async takeOut(projectId: string): Promise<boolean> {
    try {
      return await this.store.takeOut(projectId)
    } finally {
      // As in `change`.
      await this.documents.accessChanged(projectId)
    }
  }
}
