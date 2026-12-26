// Labs (#904): a link that gives each student a project of their own, and the instructors
// who see those.

import { randomUUID } from 'node:crypto'

import type { Instructor, LabDetail, LabEntry } from '../../src/fs/labs'
import { newSecret } from './shares'
import type { LabStore } from './stores'

export class Labs {
  constructor(private readonly store: LabStore) {}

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

  async describe(lab: LabEntry): Promise<LabDetail> {
    return { lab, staff: await this.store.staffOf(lab.id) }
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
    return this.store.rename(id, name)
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
    return this.store.remove(id)
  }

  /** @returns the lab's staff then, or undefined if no other instructor has that address */
  async addStaff(id: string, email: string): Promise<Instructor[] | undefined> {
    // As when signing in.
    const address = email.trim().normalize('NFC').toLowerCase()
    return (await this.store.addStaff(id, address)) ? this.store.staffOf(id) : undefined
  }

  removeStaff(id: string, userId: string): Promise<void> {
    return this.store.removeStaff(id, userId)
  }
}
