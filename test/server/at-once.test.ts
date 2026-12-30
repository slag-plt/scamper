// @vitest-environment node

import { EventEmitter, once } from 'node:events'
import {
  createServer, request, type ClientRequest, type IncomingMessage, type ServerResponse,
} from 'node:http'
import { connect, type AddressInfo } from 'node:net'
import type { ChildProcess } from 'node:child_process'
import { afterAll, beforeAll, describe, expect, test } from 'vitest'

import { AtOnce, closed, MAX_AT_ONCE, MAX_WAITING } from '../../server/src/at-once'
import { freePort, scratchIn, startServer } from './server-process'

/** Lets everything happen that is ready to. */
const soon = () => new Promise((resolve) => setTimeout(resolve, 5))

describe('the requests of a person', () => {
  /** Has requests begin, each called as given, and notes those whose turn it is. */
  function requests() {
    const atOnce = new AtOnce()
    const begun: string[] = []
    return {
      begun,
      begin: (name: string, userId = 'ada') => {
        const socket = new EventEmitter()
        const res = new EventEmitter()
        let finish = () => { /* It has not begun. */ }
        const isDone = new Promise<void>((resolve) => { finish = resolve })
        let isTaken = Promise.resolve(false)
        const work = atOnce.during(
          { socket } as unknown as IncomingMessage, res as unknown as ServerResponse,
          async (takeTurn) => {
            isTaken = takeTurn(userId)
            if (!(await isTaken)) return
            begun.push(name)
            await isDone
          })
        const close = () => { res.emit('close') }
        const end = () => {
          finish()
          close()
        }
        return { isTaken, work, finish, close, end }
      },
    }
  }

  const names = (from: number, to: number) =>
    Array.from({ length: to - from }, (_, i) => (from + i).toString())

  test('are answered at once, up to a point, and then as others end', async () => {
    const { begun, begin } = requests()
    const all = names(0, MAX_AT_ONCE + 3).map((name) => begin(name))
    await soon()
    expect(begun).toEqual(names(0, MAX_AT_ONCE))
    all[5].end()
    await soon()
    expect(begun).toEqual(names(0, MAX_AT_ONCE + 1))
    for (const { end } of all) end()
    await soon()
    expect(begun).toEqual(names(0, MAX_AT_ONCE + 3))

    // None of their places is left behind, or taken twice.
    begun.length = 0
    for (const name of names(0, MAX_AT_ONCE + 1)) begin(name)
    await soon()
    expect(begun).toEqual(names(0, MAX_AT_ONCE))
  })

  test('are never more at once, whether others wait or not when one ends', async () => {
    const { begun, begin } = requests()
    const all = names(0, MAX_AT_ONCE + 2).map((name) => begin(name))
    await soon()
    // Two are followed by others, and then all but one of the rest by nobody.
    for (const { end } of all.slice(0, MAX_AT_ONCE + 1)) end()
    await soon()
    expect(begun).toHaveLength(MAX_AT_ONCE + 2)
    begun.length = 0
    for (const name of names(0, MAX_AT_ONCE)) begin(name)
    await soon()
    expect(begun).toHaveLength(MAX_AT_ONCE - 1)
  })

  test('do not take more places when they follow others', async () => {
    const { begun, begin } = requests()
    const all = names(0, MAX_AT_ONCE + 5).map((name) => begin(name))
    await soon()
    for (const { end } of all.slice(0, 5)) end()
    await soon()
    expect(begun).toHaveLength(MAX_AT_ONCE + 5)
    begin('one more')
    await soon()
    expect(begun).not.toContain('one more')
  })

  test('keep their place until they are done, and their answer is sent', async () => {
    const { begun, begin } = requests()
    const all = names(0, MAX_AT_ONCE + 2).map((name) => begin(name))
    await soon()
    // As when the connection breaks, while something is still being saved.
    all[0].close()
    // And as when someone takes long to read an answer.
    all[1].finish()
    await soon()
    expect(begun).toHaveLength(MAX_AT_ONCE)
    all[0].finish()
    await soon()
    expect(begun).toHaveLength(MAX_AT_ONCE + 1)
    all[1].close()
    await soon()
    expect(begun).toHaveLength(MAX_AT_ONCE + 2)
  })

  test('leave their place also if they fail', async () => {
    const atOnce = new AtOnce()
    const fail = async () => {
      const [socket, res] = [new EventEmitter(), new EventEmitter()]
      const work = atOnce.during(
        { socket } as unknown as IncomingMessage, res as unknown as ServerResponse,
        async (takeTurn) => {
          await takeTurn('ada')
          throw new Error('the database went')
        })
      await expect(work).rejects.toThrow('the database went')
      res.emit('close')
      await soon()
      // Nothing is left behind on a connection that is used again.
      expect(socket.listenerCount('close')).toBe(0)
    }
    for (let i = 0; i < MAX_AT_ONCE + 1; i++) await fail()
  })

  test('do not keep anyone else waiting', async () => {
    const { begun, begin } = requests()
    for (const name of names(0, MAX_AT_ONCE + 1)) begin(name)
    begin('of Ben', 'ben')
    await soon()
    expect(begun).toHaveLength(MAX_AT_ONCE + 1)
    expect(begun).toContain('of Ben')
  })

  test('leave their place to the next if they are given up while they wait', async () => {
    const { begun, begin } = requests()
    const [first] = names(0, MAX_AT_ONCE).map((name) => begin(name))
    begin('given up').end()
    begin('last')
    await soon()
    first.end()
    await soon()
    expect(begun.slice(MAX_AT_ONCE)).toEqual(['given up', 'last'])
  })

  test('are refused if far too many wait', async () => {
    const { begun, begin } = requests()
    const all = names(0, MAX_AT_ONCE + MAX_WAITING).map((name) => begin(name))
    expect(await begin('one more').isTaken).toBe(false)
    all[0].end()
    await soon()
    const { isTaken } = begin('one more')
    for (const { end } of all) end()
    expect(await isTaken).toBe(true)
    expect(begun.at(-1)).toBe('one more')
  })
})

test('requests that were sent ahead are over once their connection breaks', async () => {
  const all: Promise<void>[] = []
  let begun = () => { /* not yet */ }
  const areBegun = new Promise<void>((resolve) => { begun = resolve })
  // Which answers none of them.
  const server = createServer((req, res) => {
    all.push(closed(req, res))
    if (all.length === 3) begun()
  })
  server.listen(0, '127.0.0.1')
  await once(server, 'listening')
  const socket = connect((server.address() as AddressInfo).port, '127.0.0.1')
  socket.write('GET / HTTP/1.1\r\nHost: x\r\n\r\n'.repeat(3))
  await areBegun
  socket.destroy()
  expect(await Promise.all(all)).toHaveLength(3)
  server.close()
})

describe('a server', () => {
  let server: ChildProcess
  let api: string
  let file: string

  beforeAll(async () => {
    const port = await freePort()
    server = await startServer(port, { SCAMPER_STUB: '1', DATABASE_URL: '' })
    api = `http://127.0.0.1:${port}/api/v1`
    file = `${await scratchIn(api)}/fs/files/a.scm`
  })

  afterAll(() => { server.kill('SIGKILL') })

  /** Begins as many saves as are answered at once, none of which ends by itself. */
  async function saveSlowly(): Promise<ClientRequest[]> {
    const saves = Array.from({ length: MAX_AT_ONCE }, () => {
      const save = request(file, {
        method: 'PUT', agent: false, headers: { 'Content-Type': 'application/octet-stream' },
      })
      save.on('error', () => { /* It is given up below. */ })
      save.write('(+ 1 ')
      return save
    })
    await new Promise((resolve) => setTimeout(resolve, 200))
    return saves
  }

  const askForProjects = async () => (await fetch(`${api}/projects`)).status

  test('goes on with a request once another ends, and says at any time that it is well', async () => {
    const saves = await saveSlowly()
    let isAnswered = false
    const asked = askForProjects().finally(() => { isAnswered = true })
    expect((await fetch(`${api}/health`)).status).toBe(200)
    await new Promise((resolve) => setTimeout(resolve, 200))
    expect(isAnswered).toBe(false)
    // As when its connection breaks.
    saves[0].destroy()
    expect(await asked).toBe(200)

    saves[1].end('2)')
    const [response] = await once(saves[1], 'response') as [{ statusCode: number }]
    expect(response.statusCode).toBe(204)
    for (const save of saves) save.destroy()
  })

  test('refuses a request if far too many wait, and answers those', async () => {
    const saves = await saveSlowly()
    const asked = Array.from({ length: MAX_WAITING + 1 }, askForProjects)
    expect(await Promise.race(asked)).toBe(429)
    for (const save of saves) save.destroy()
    expect((await Promise.all(asked)).filter((status) => status === 200)).toHaveLength(MAX_WAITING)
  })
})
