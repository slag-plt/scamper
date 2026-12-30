/** The most ids of one person to remember for a document. Each page that opens it has one. */
export const MAX_IDS = 100

interface Owner {
  userId: string
  /** Whether the server has got from their page all that was typed under this id. */
  hasSynced: boolean
}

/**
 * Whose the ids are under which pages edit a document (#983). Yjs believes what a page says,
 * but with the id of someone else's page it could take that one's place: hide its cursor, or
 * have what is typed there without a connection taken for old.
 */
export class PageIds<Page extends object> {
  private readonly owners = new Map<number, Owner>()
  private readonly own = new WeakMap<Page, number>()
  /** Those from which the server has got all that was typed there before they came. */
  private readonly complete = new WeakSet<Page>()

  /**
   * @param page of `userId`
   * @returns whether `id` is that of `page`: the first that it says, unless it is known to be
   *          someone else's
   */
  claim(page: Page, userId: string, id: number): boolean {
    const own = this.own.get(page)
    if (own !== undefined) return own === id
    if ((this.owners.get(id)?.userId ?? userId) !== userId) return false

    this.own.set(page, id)
    const owner = this.add(id, userId)
    if (this.complete.has(page)) owner.hasSynced = true
    return true
  }

  /** @returns whose `id` is: that of `userId`, unless it is known to be someone else's */
  private add(id: number, userId: string): Owner {
    const known = this.owners.get(id)
    if (known !== undefined) return known
    const owner = { userId, hasSynced: false }
    this.owners.set(id, owner)
    const theirs = [...this.owners].filter(([, each]) => each.userId === userId)
    if (theirs.length > MAX_IDS) this.owners.delete(theirs[0][0])
    return owner
  }

  /** @returns whether `page` has said that `id` is its own */
  isOwn(page: Page, id: number): boolean {
    return this.own.get(page) === id
  }

  /** Notes that the server has all that was typed on `page` before it came. */
  synced(page: Page): void {
    this.complete.add(page)
    const owner = this.owners.get(this.own.get(page) ?? NaN)
    if (owner !== undefined) owner.hasSynced = true
  }

  /** Notes that the server may have lost what was typed last, under any of these ids. */
  forgetSynced(): void {
    for (const owner of this.owners.values()) owner.hasSynced = false
  }

  /**
   * @returns whether a page of `userId` may bring something new that was typed under `id`.
   *          If the server ended before it stored an edit, any page that has it brings it back.
   *          But once the page has come on which it was typed, there is nothing left to bring.
   */
  mayTypeAs(userId: string, id: number): boolean {
    const owner = this.owners.get(id)
    return owner === undefined || owner.userId === userId || !owner.hasSynced
  }
}
