// Who may open which file (#903). The routes and the live channel both ask here, and
// every change of it is made here, so that nobody keeps a file open that they may not.

import { randomBytes } from 'node:crypto'

import type { Access, Linked, SharedFile, Sharing } from '../../src/live/sharing'
import type { Documents, FileName } from './documents'
import type { FoundFile, ShareStore } from './stores'

export class Shares {
  constructor(
    private readonly store: ShareStore,
    private readonly documents: Documents,
  ) {}

  // ---------- for a file's owner ----------

  /** @returns who has the file, or undefined if there is no such file */
  sharingOf(file: FileName): Promise<Sharing | undefined> {
    return this.store.sharingOf(file)
  }

  /** Makes a link to the file, unless there is one. */
  addLink(file: FileName, access: Access): Promise<void> {
    // Too long to guess, since knowing it is all that it takes.
    return this.store.addLink(file, access, randomBytes(16).toString('base64url'))
  }

  /** Ends a link. Those who have followed it keep the file. */
  removeLink(file: FileName, access: Access): Promise<void> {
    return this.store.removeLink(file, access)
  }

  /**
   * Takes the file from the member `userId`, or from everyone. That ends its links as
   * well: whoever has followed one could do so again.
   */
  remove(file: FileName, userId?: string): Promise<void> {
    return this.change(file.owner, this.store.remove(file, userId))
  }

  // ---------- for those it is shared with ----------

  /** @returns where the link `token` leads `userId`, or undefined if nowhere */
  async follow(userId: string, token: string): Promise<Linked | undefined> {
    const link = await this.store.linked(token)
    if (link === undefined) return undefined
    if (link.owner === userId) return { kind: 'mine', name: link.name }

    await this.change(link.owner, this.store.join(userId, token))
    const file = await this.store.find(userId, link.id)
    return file && { kind: 'shared', ...toSharedFile(file) }
  }

  /** @returns the files that are shared with `userId`, by name */
  async sharedWith(userId: string): Promise<SharedFile[]> {
    return (await this.store.sharedWith(userId)).map(toSharedFile)
  }

  /** @returns the file `id`, or undefined if it is not shared with `userId` */
  find(userId: string, id: string): Promise<FoundFile | undefined> {
    return this.store.find(userId, id)
  }

  /** Gives up a file. @returns false if `userId` did not have it */
  async leave(userId: string, id: string): Promise<boolean> {
    const file = await this.store.find(userId, id)
    if (file === undefined) return false
    await this.change(file.owner, this.store.leave(userId, id))
    return true
  }

  /** @returns what `userId` may do with a document's file, or undefined if nothing */
  accessTo(userId: string, docId: string): Promise<Access | undefined> {
    return this.store.accessTo(userId, docId)
  }

  /** Waits for a change of who may open the files of `owner`, and has it take effect. */
  private async change(owner: string, making: Promise<void>): Promise<void> {
    try {
      await making
    } finally {
      // Also if it failed: it is made all the same if only the answer was lost.
      await this.documents.accessChanged(owner)
    }
  }
}

/** @returns what whoever has the file may know of it, which is not its owner's id */
export function toSharedFile({ id, name, ownerName, access }: FoundFile): SharedFile {
  return { id, name, owner: ownerName, access }
}
