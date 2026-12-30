// @vitest-environment node

// How the server shares its time and memory among those who are connected (#982).

import { EventEmitter } from 'node:events'
import { PassThrough } from 'node:stream'
import { setTimeout as sleep } from 'node:timers/promises'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import type { WebSocket } from 'ws'

import { FairShare } from '../../server/src/fair-share'
import { LiveTraffic } from '../../server/src/live-traffic'

const MB = 1024 * 1024

describe('the time of the server', () => {
  let share: FairShare

  beforeEach(() => {
    vi.useFakeTimers({ toFake: ['performance'] })
    share = new FairShare()
  })

  afterEach(() => { vi.useRealTimers() })

  test('is anyone\'s for two seconds, and then for a tenth', () => {
    share.spend('ada', 1500)
    expect(share.waitFor('ada')).toBe(0)
    share.spend('ada', 600)
    expect(share.waitFor('ada')).toBeCloseTo(1000)
    expect(share.waitFor('ben')).toBe(0)
    vi.advanceTimersByTime(1000)
    expect(share.waitFor('ada')).toBe(0)
    share.spend('ada', 10)
    expect(share.waitFor('ada')).toBeCloseTo(100)
  })

  test('is not saved up', () => {
    vi.advanceTimersByTime(60 * 60 * 1000)
    share.spend('ada', 2100)
    expect(share.waitFor('ada')).toBeCloseTo(1000)
  })
})

describe('taking a share', () => {
  test('waits for the one before, unless that took less than was thought', async () => {
    const share = new FairShare()
    await share.take('ada', 3000)
    const taken = vi.fn()
    void share.take('ada', 1).then(taken)
    await share.take('ben', 1)
    await sleep(120)
    expect(taken).not.toHaveBeenCalled()
    share.spend('ada', -3000)
    await vi.waitFor(() => { expect(taken).toHaveBeenCalled() })
  })
})

describe('messages', () => {
  /** What the server sees of a page's socket. */
  class Socket extends EventEmitter {
    readonly OPEN = 1
    readyState = 1
    bufferedAmount = 0
    readonly stream = new PassThrough()
    readonly send = vi.fn(({ length }: Uint8Array) => { this.bufferedAmount += length })

    terminate = vi.fn(() => {
      this.readyState = 3
      this.emit('close')
    })

    /** Has the start of a message arrive, which begins with `first`. */
    begin(first: number, bytes: number): Buffer {
      const data = Buffer.alloc(bytes, first)
      this.stream.emit('data', data)
      return data
    }

    /** Has a whole message arrive. */
    say(first: number, bytes = 1) {
      this.emit('message', this.begin(first, bytes))
    }
  }

  let waits: Partial<Record<string, number>>
  let traffic: LiveTraffic
  let handled: string[]

  beforeEach(() => {
    // Of this test only: messages of the last can still be waiting.
    const ofTest: typeof waits = {}
    waits = ofTest
    handled = []
    traffic = new LiveTraffic({ waitFor: (userId) => ofTest[userId] ?? 0 })
  })

  /** Opens a socket of `userId`, whose messages are noted as `name` and how they begin. */
  function open(userId: string, name = userId, isInTurns?: boolean) {
    const socket = new Socket()
    const messages = traffic.open(
      socket as unknown as WebSocket, socket.stream, userId,
      ([first]) => { handled.push(`${name}${first}`) }, isInTurns)
    return { socket, ...messages }
  }

  const allHandled = (...expected: string[]) =>
    vi.waitFor(() => { expect(handled).toEqual(expected) })

  test('of several pages are handled in turns, each page\'s in order', async () => {
    const [ada, ben] = [open('ada'), open('ben')]
    for (const n of [1, 2, 3]) ada.socket.say(n)
    ben.socket.say(1)
    await allHandled('ada1', 'ben1', 'ada2', 'ada3')
  })

  test('leave time for everything else in between', async () => {
    const { socket } = open('ada')
    for (const n of [1, 2, 3]) socket.say(n)
    setImmediate(() => { handled.push('something else') })
    await allHandled('ada1', 'something else', 'ada2', 'ada3')
  })

  test('of a page that watches a lab do not', async () => {
    const { socket } = open('ada', 'ada', false)
    for (const n of [1, 2]) socket.say(n)
    setImmediate(() => { handled.push('something else') })
    await allHandled('ada1', 'ada2', 'something else')
  })

  test('wait for as long as the server does not work for whoever sent them', async () => {
    waits.ada = 20
    const [ada, ben] = [open('ada'), open('ben')]
    ada.socket.say(1)
    ben.socket.say(1)
    await sleep(100)
    expect(handled).toEqual(['ben1'])
    waits.ada = 0
    await allHandled('ben1', 'ada1')
  })

  test('that arrived before the page closed are all handled first', async () => {
    const { socket, finish } = open('ada')
    for (const n of [1, 2, 3]) socket.say(n)
    socket.readyState = 3
    socket.emit('close')
    await finish()
    expect(handled).toEqual(['ada1', 'ada2', 'ada3'])
  })

  test('are thrown away once they are no longer wanted', async () => {
    const { socket, finish, clear } = open('ada')
    for (const n of [1, 2]) socket.say(n)
    clear()
    await finish()
    await sleep(20)
    expect(handled).toEqual([])
  })

  test('of a page that does not read its answers wait until it has', async () => {
    const { socket, send } = open('ada')
    send(new Uint8Array(2 * MB))
    socket.say(1)
    await sleep(100)
    expect(handled).toEqual([])
    socket.bufferedAmount = 0
    await allHandled('ada1')
  })

  test.each([
    ['whole', 'say'],
    ['unfinished', 'begin'],
  ] as const)('that are %s end the socket if they are too much for one person', (_, how) => {
    waits.ada = 1000
    waits.ben = 1000
    const sockets = Array.from({ length: 5 }, () => open('ada').socket)
    const ben = open('ben').socket
    for (const socket of [...sockets.slice(0, 4), ben]) socket[how](1, 7 * MB)
    expect(sockets.some(({ terminate }) => terminate.mock.calls.length > 0)).toBe(false)
    sockets[4][how](1, 7 * MB)
    expect(sockets.map(({ terminate }) => terminate.mock.calls.length)).toEqual([0, 0, 0, 0, 1])
    expect(ben.terminate).not.toHaveBeenCalled()
  })

  test('count only until they are handled', async () => {
    const { socket } = open('ada')
    for (let n = 1; n <= 8; n++) {
      socket.say(n, 7 * MB)
      await vi.waitFor(() => { expect(handled).toHaveLength(n) })
    }
    expect(socket.terminate).not.toHaveBeenCalled()
  })

  test('that arrive in very many parts count for more than their bytes', async () => {
    const { socket } = open('ada')
    for (let i = 0; i < 100_000; i++) socket.begin(1, 1)
    expect(socket.terminate).not.toHaveBeenCalled()
    // Which is over with the message.
    socket.say(1, 1)
    await vi.waitFor(() => { expect(handled).toHaveLength(1) })
    for (let i = 0; i < 100_000; i++) socket.begin(1, 1)
    expect(socket.terminate).not.toHaveBeenCalled()
    for (let i = 0; i < 100_000; i++) socket.begin(1, 1)
    expect(socket.terminate).toHaveBeenCalled()
  })

  test('end the socket with the most to read if one person has too much', () => {
    const [some, most, ben] = [open('ada'), open('ada'), open('ben')]
    most.send(new Uint8Array(20 * MB))
    ben.send(new Uint8Array(20 * MB))
    some.send(new Uint8Array(10 * MB))
    expect(most.socket.terminate).not.toHaveBeenCalled()
    some.send(new Uint8Array(3 * MB))
    expect(most.socket.terminate).toHaveBeenCalledOnce()
    expect(some.socket.terminate).not.toHaveBeenCalled()
    expect(ben.socket.terminate).not.toHaveBeenCalled()
  })
})
