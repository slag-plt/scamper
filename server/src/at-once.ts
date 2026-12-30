import type { IncomingMessage, ServerResponse } from 'node:http'

/** How many requests of one person are answered at once. A browser may well send that many. */
export const MAX_AT_ONCE = 20

/** How many more may wait. Each takes little, since nothing of it is read. */
export const MAX_WAITING = 500

/** Waits until it is someone's turn. @returns false if too many wait already */
export type TakeTurn = (userId: string) => Promise<boolean>

/**
 * Has the requests of each person wait for each other if there are very many. A request can
 * keep 8 MB in memory, for as long as someone takes to send or to read them, and without
 * this, one person could fill all of it.
 */
export class AtOnce {
  /** How many of each person's are under way, and what has each of the others begin. */
  private readonly people = new Map<string, { open: number; waiting: (() => void)[] }>()

  /**
   * Does `work` to answer a request. If that takes a turn, the turn lasts until the work is
   * done and the answer is sent. Either can be last: the work goes on if the connection
   * breaks, and an answer can take long to send.
   */
  async during(
    req: IncomingMessage,
    res: ServerResponse,
    work: (takeTurn: TakeTurn) => Promise<void>,
  ): Promise<void> {
    const isClosed = closed(req, res)
    let leave = () => { /* It has no turn yet. */ }
    try {
      await work(async (userId) => {
        const place = await this.takePlace(userId)
        if (place !== undefined) leave = place
        return place !== undefined
      })
    } finally {
      void isClosed.then(() => { leave() })
    }
  }

  /** @returns what gives the place back, or undefined if there is none to wait for */
  private async takePlace(userId: string): Promise<(() => void) | undefined> {
    const person = this.people.get(userId) ?? { open: 0, waiting: [] }
    if (person.waiting.length >= MAX_WAITING) return undefined
    this.people.set(userId, person)
    if (person.open < MAX_AT_ONCE) person.open++
    // Whoever is done leaves their place to this one, so `open` stays as it is.
    else await new Promise<void>((resolve) => person.waiting.push(resolve))

    return () => {
      const next = person.waiting.shift()
      if (next !== undefined) next()
      else if (--person.open === 0) this.people.delete(userId)
    }
  }
}

/** @returns once a request's answer is sent, or its connection breaks */
export function closed({ socket }: IncomingMessage, res: ServerResponse): Promise<void> {
  return new Promise((resolve) => {
    const end = () => {
      res.off('close', end)
      socket.off('close', end)
      resolve()
    }
    res.on('close', end)
    // Node 22 does not tell a `res` that waits for an earlier one of the same connection.
    socket.on('close', end)
  })
}
