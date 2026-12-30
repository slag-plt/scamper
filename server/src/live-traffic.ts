// What waits on the live sockets, for the server to get to it or for a page to read it, and
// how much of that there may be for one person (#982).

import type { Duplex } from 'node:stream'
import { setTimeout as sleep, setImmediate as nextRound } from 'node:timers/promises'
import type { WebSocket } from 'ws'

import { LOOK_MS, type FairShare } from './fair-share'

/** How much of what one person sends may wait. The longest paste takes 8 MB. */
const MAX_WAITING_BYTES = 32 * 1024 * 1024

/** What a message takes in memory besides its bytes, about. */
const MESSAGE_BYTES = 500

/** What each part of an unfinished message does, about. One can be a single byte. */
const PART_BYTES = 200

/** How much of what they are sent may wait, since their pages do not read it. */
const MAX_UNREAD_BYTES = 32 * 1024 * 1024

/**
 * How much of that one page may have for the next of its messages to be taken. A few bytes
 * are enough to ask for a whole file.
 */
const MAX_UNREAD_TO_ASK = 1024 * 1024

interface Person {
  /** How many bytes what they sent takes while it waits, on all of their sockets. */
  waiting: number
  sockets: Set<WebSocket>
}

export class LiveTraffic {
  private readonly people = new Map<string, Person>()

  constructor(private readonly share: Pick<FairShare, 'waitFor'>) {}

  /**
   * Takes the messages of `socket`, a page of `userId`.
   * @param stream that they arrive on, also those that the page never finishes
   * @param handle is given one after the other, in turns with those of other sockets, and
   *        only while the server works for `userId`
   * @param isInTurns is false for a page that watches a lab, which asks for hundreds of files
   *        at once. In turns, what it says of the first would wait until all have loaded.
   * @returns `send` to answer, `finish` to wait for all that has arrived to be handled, and
   *          `clear` to throw it away
   */
  open(
    socket: WebSocket,
    stream: Duplex,
    userId: string,
    handle: (message: Uint8Array) => void,
    isInTurns = true,
  ) {
    const person = this.people.get(userId) ?? { waiting: 0, sockets: new Set() }
    this.people.set(userId, person)
    person.sockets.add(socket)

    const messages: Uint8Array[] = []
    let unfinished = 0
    let handling: Promise<void> | undefined

    const finishOne = () => {
      person.waiting -= unfinished
      unfinished = 0
    }
    const clear = () => {
      for (const { length } of messages.splice(0)) person.waiting -= length + MESSAGE_BYTES
    }

    const handleAll = async () => {
      while (messages.length > 0) {
        await this.turnOf(socket, userId)
        const message = messages.shift()
        if (message === undefined) break
        person.waiting -= message.length + MESSAGE_BYTES
        handle(message)
        // By then it is done, and what it took is known.
        if (isInTurns) await nextRound()
      }
      handling = undefined
    }

    // Before the socket gets it, and makes a message of it.
    stream.prependListener('data', ({ length }: Buffer) => {
      unfinished += length + PART_BYTES
      person.waiting += length + PART_BYTES
      if (person.waiting <= MAX_WAITING_BYTES) return
      clear()
      socket.terminate()
    })
    socket.on('message', (data: Buffer) => {
      finishOne()
      person.waiting += data.length + MESSAGE_BYTES
      messages.push(new Uint8Array(data))
      handling ??= handleAll()
    })
    socket.on('close', () => {
      finishOne()
      person.sockets.delete(socket)
    })

    return {
      send: (message: Uint8Array) => {
        socket.send(message)
        endUnread(person.sockets)
      },
      finish: async () => { if (messages.length > 0) await handling },
      clear,
    }
  }

  /** Waits until the server works for `userId`, and their page has read what it was sent. */
  private async turnOf(socket: WebSocket, userId: string) {
    const isBehind = () =>
      socket.readyState === socket.OPEN && socket.bufferedAmount > MAX_UNREAD_TO_ASK
    // Not all of the time at once: it can turn out that the server has worked for less.
    while (this.share.waitFor(userId) > 0 || isBehind()) {
      await sleep(LOOK_MS, undefined, { ref: false })
    }
  }
}

/** Ends the socket of one person that has the most to read, if they all have too much. */
function endUnread(sockets: ReadonlySet<WebSocket>): void {
  const open = [...sockets].filter(({ readyState, OPEN }) => readyState === OPEN)
  const unread = open.reduce((sum, { bufferedAmount }) => sum + bufferedAmount, 0)
  if (unread <= MAX_UNREAD_BYTES) return
  open.reduce((most, each) => each.bufferedAmount > most.bufferedAmount ? each : most).terminate()
}
