import { HocuspocusProvider } from '@hocuspocus/provider'
import { findByRole, getAllByRole, queryByRole } from '@testing-library/dom'
import { mount } from '@vue/test-utils'
import { afterEach, beforeEach, describe, expect, test, vi } from 'vitest'
import { Awareness } from 'y-protocols/awareness'
import * as Y from 'yjs'

import { setLabView } from '../../../src/app/labs/lab-view'
import LabsApp from '../../../src/app/labs/LabsApp.vue'
import { firstOf } from '../../../src/app/labs/use-watched-file'
import { WatchedFile } from '../../../src/app/labs/watched-file'
import * as Connectivity from '../../../src/app/web/connectivity'
import { SAY_HERE_MS } from '../../../src/app/web/live-document'
import { OPEN_WITHIN_MS } from '../../../src/app/web/live-files'
import { labsPageWith } from '../../../src/app/web/page-project'
import { setAccount } from '../../../src/fs/account'
import { ServerProjects } from '../../../src/fs/server-projects'
import { ANSWER_TIMEOUT_MS } from '../../../src/fs/unreachable'
import { textIn } from '../../../src/live/text'
import { required } from '../../dom'
import { connectPage, type LivePage } from '../../server/live-page'
import { USER } from '../../stubs/file-server'
import { LiveServer } from '../../stubs/live-server'
import { installMemoryStorage, uninstallMemoryStorage } from '../../stubs/memory-storage'
import { button, says } from '../page'

// The page of a lab with its tiles (#904), and the server's own code at the other end. Ada
// watches, and the students type at computers of their own. Where a tile scrolls to is for
// a browser: see watched-text.browser.test.ts.

const site = vi.hoisted((): { projects: unknown; restart: () => void } =>
  ({ projects: undefined, restart: vi.fn() }))
vi.mock('../../../src/app/web/server-session', () => ({
  serverProjects: () => Promise.resolve(site.projects),
  serverSession: () => ({
    client: {},
    methods: { password: true },
    user: { id: 'user-1', name: 'Ada', email: 'ada@example.edu' },
  }),
  restart: site.restart,
}))

let server: LiveServer
let lab: { id: string; link: string }
let unmount: (() => void) | undefined
const pages: LivePage[] = []

beforeEach(async () => {
  installMemoryStorage()
  setLabView('tiles')
  setAccount(USER)
  await startServer()
})

afterEach(async () => {
  unmount?.()
  unmount = undefined
  for (const page of pages.splice(0)) page.provider.destroy()
  Connectivity.stop()
  setAccount(null)
  await server.stop()
  window.history.replaceState(null, '', '/')
  vi.useRealTimers()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  uninstallMemoryStorage()
})

/** Starts a server on which Ada has a lab, whose starter has `files`. */
async function startServer(isLive = true) {
  server = await LiveServer.start(isLive)
  site.projects = new ServerProjects(server.url)
  const { projects, labs } = server.stores
  projects.instructors.add(USER)
  await projects.create({ id: 'starter', ownerId: USER, name: 'starter' })
  const made = required(await labs.create(USER, 'Lab 3', 'starter'), 'the lab')
  lab = { id: made.id, link: required(made.link, 'its link') }
}

const save = (
  projectId: string, name: string, contents: string | Uint8Array, author?: string) =>
  server.stores.documents.write(
    { projectId, name },
    typeof contents === 'string' ? new TextEncoder().encode(contents) : contents,
    undefined, author)

/** Has a student start the lab. @returns the id of their project */
const begin = async (student: string) =>
  required(await server.stores.labs.start(student, lab.link), 'the project').id

/** Does something six minutes ago. */
async function longAgo(what: () => Promise<void>) {
  vi.useFakeTimers({ toFake: ['Date'], now: Date.now() - 6 * 60_000 })
  await what()
  vi.useRealTimers()
}

/** Has a student join a project of someone else. */
async function join(student: string, project: string) {
  const { shares } = server.stores
  await shares.addLink(project, 'edit')
  const { links } = await shares.sharingOf(project)
  await shares.follow(student, required(links.edit, 'the link'))
}

/** Has a student open a file, at a computer of their own. */
async function open(student: string, project: string, name: string) {
  const opened = await server.stores.documents.open({ projectId: project, name })
  if (typeof opened !== 'object') throw new Error(`${name} is not live`)
  const watcher = server.user
  server.user = { id: student, name: student }
  const page = connectPage(
    opened.docId, Number(new URL(server.url).port), {}, `?project=${project}`)
  pages.push(page)
  await vi.waitFor(() => { expect(page.provider.synced).toBe(true) })
  page.provider.setAwarenessField('cursor', null)
  server.user = watcher
  return page
}

/** @returns the sockets that this page makes from now on */
function noteSockets() {
  const sockets: WebSocket[] = []
  const Real = globalThis.WebSocket
  vi.stubGlobal('WebSocket', class extends Real {
    constructor(url: string) {
      super(url)
      sockets.push(this)
    }
  })
  return sockets
}

/** @returns what tells whether the server has a file open for some page */
async function opennessOf(project: string, name: string) {
  const opened = await server.stores.documents.open({ projectId: project, name })
  if (typeof opened !== 'object') throw new Error(`${name} is not live`)
  return () => server.stores.documents.statusOf(opened.docId) !== undefined
}

/** Waits until the server knows that a student has edited `project` after `before`. */
async function isNoted(project: string, before: string | null = null) {
  await vi.waitFor(async () => {
    const found = required(await server.stores.labs.find(USER, lab.id), 'the lab')
    const { groups } = await server.stores.labs.describe(found)
    const { editedAt } = required(groups.find(({ id }) => id === project), 'the group')
    expect(editedAt).not.toBe(before)
  }, { timeout: 3000 })
}

/** Has the page ask for the groups again, as it does every few seconds. */
const askAgain = () => window.dispatchEvent(new Event('focus'))

/** Opens the page of the lab. */
async function start() {
  window.history.replaceState(null, '', `/${labsPageWith(lab.id)}`)
  const page = mount(LabsApp, { attachTo: document.body })
  unmount = () => { page.unmount() }
  await says('New students')
}

const tiles = () => {
  const list = queryByRole(document.body, 'list', { name: 'Groups' })
  return list === null ? [] : getAllByRole(list, 'listitem')
}

/** @returns what a tile says at its top: who, which file, and when */
const headingOf = (tile: HTMLElement) =>
  [...required(tile.querySelector('.heading'), 'a heading').children]
    .map((part) => part.textContent.replace(/\s+/g, ' ').replace(/ (?=,|$)/g, '').trim())
const textOf = (tile: HTMLElement) =>
  [...tile.querySelectorAll('.cm-line')].map((line) => line.textContent).join('\n')
const markedIn = (tile: HTMLElement) => tile.querySelector('.cm-last-edit')?.textContent

/** Waits until there is a tile for each of `expected`, with that heading and that text. */
const areShown = (...expected: { heading: string[]; text: string }[]) =>
  vi.waitFor(() => {
    expect(tiles().map((tile) => ({
      heading: headingOf(tile),
      text: tile.querySelector('.cm-line') === null
        ? required(tile.querySelector('.note'), 'a note').textContent
        : textOf(tile),
    }))).toEqual(expected)
  }, { timeout: 5000 })

describe('a tile', () => {
  test('has the first program until someone edits, and says that nobody has', async () => {
    for (const name of ['notes.txt', 'b.scm', 'a.scm', 'cat.png']) {
      await save('starter', name, `in ${name}`)
    }
    await begin('ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'in a.scm' })
    expect(markedIn(tiles()[0])).toBeUndefined()
  })

  test('has a text if there is no program, and says so if there are no files', async () => {
    const [ben, cleo] = [await begin('ben'), await begin('cleo')]
    await save(ben, 'notes.txt', 'mine')
    await start()
    await areShown(
      { heading: ['ben', 'notes.txt', 'no edits yet'], text: 'mine' },
      { heading: ['cleo', '', 'no edits yet'], text: 'No files' })
    await save(cleo, 'new.scm', 'here now', 'cleo')
    askAgain()
    await areShown(
      { heading: ['ben', 'notes.txt', 'no edits yet'], text: 'mine' },
      { heading: ['cleo', 'new.scm', 'just now'], text: 'here now' })
  })

  test('follows what is typed, and marks where', async () => {
    await save('starter', 'lab.scm', 'one\ntwo\nthree')
    const project = await begin('ben')
    await start()
    await areShown({ heading: ['ben', 'lab.scm', 'no edits yet'], text: 'one\ntwo\nthree' })

    const ben = await open('ben', project, 'lab.scm')
    ben.type('one\ntwo!\nthree')
    // Without asking.
    await areShown({ heading: ['ben', 'lab.scm', 'no edits yet'], text: 'one\ntwo!\nthree' })
    await isNoted(project)
    askAgain()
    await areShown({ heading: ['ben', 'lab.scm', 'just now'], text: 'one\ntwo!\nthree' })
    expect(markedIn(tiles()[0])).toBe('two!')
    // Also for a page that comes later.
    unmount?.()
    await start()
    await areShown({ heading: ['ben', 'lab.scm', 'just now'], text: 'one\ntwo!\nthree' })
    expect(markedIn(tiles()[0])).toBe('two!')

    // The place holds while the text around it changes, by whomever.
    textIn(ben.provider.document).insert(0, 'zero\n')
    await areShown({ heading: ['ben', 'lab.scm', 'just now'], text: 'zero\none\ntwo!\nthree' })
    expect(markedIn(tiles()[0])).toBe('two!')
  })

  test('goes to the file that was edited last, but stays if that is an image', async () => {
    for (const name of ['a.scm', 'b.scm']) await save('starter', name, `in ${name}`)
    const project = await begin('ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'in a.scm' })
    const isOpen = await opennessOf(project, 'a.scm')
    expect(isOpen()).toBe(true)
    await save(project, 'b.scm', 'new', 'ben')
    askAgain()
    await areShown({ heading: ['ben', 'b.scm', 'just now'], text: 'new' })
    await vi.waitFor(() => { expect(isOpen()).toBe(false) })

    await save(project, 'cat.png', 'an image', 'ben')
    const list = vi.spyOn(server.stores.labs, 'describe')
    askAgain()
    await vi.waitFor(() => { expect(list).toHaveBeenCalled() })
    await new Promise((resolve) => setTimeout(resolve, 100))
    await areShown({ heading: ['ben', 'b.scm', 'just now'], text: 'new' })
  })

  test('has the new name of a file, and the file once it is gone', async () => {
    for (const name of ['a.scm', 'b.scm']) await save('starter', name, `in ${name}`)
    const project = await begin('ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'in a.scm' })
    expect(tiles()[0].querySelector('.cm-line span')).not.toBeNull()
    await server.stores.documents.rename({ projectId: project, name: 'a.scm' }, 'notes.txt')
    await areShown({ heading: ['ben', 'notes.txt', 'no edits yet'], text: 'in a.scm' })
    // It is no program any more.
    expect(tiles()[0].querySelector('.cm-line span')).toBeNull()
    await server.stores.documents.remove({ projectId: project, name: 'notes.txt' }, new Date())
    // What is there is out of date.
    await vi.waitFor(() => { expect(tiles()[0].classList).toContain('stale') })
    askAgain()
    await areShown({ heading: ['ben', 'b.scm', 'no edits yet'], text: 'in b.scm' })
    expect(tiles()[0].classList).not.toContain('stale')
  })

  test('has nothing of a file that is gone, or is no text any more', async () => {
    await save('starter', 'a.scm', 'one')
    const project = await begin('ben')
    await save(project, 'a.scm', 'two', 'ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'just now'], text: 'two' })
    await save(project, 'a.scm', new Uint8Array([0xff, 0xfe, 0x00]), 'ben')
    askAgain()
    await areShown({ heading: ['ben', '', 'just now'], text: 'a.scm cannot be shown.' })
    await save(project, 'a.scm', 'three', 'ben')
    askAgain()
    await areShown({ heading: ['ben', 'a.scm', 'just now'], text: 'three' })
    await server.stores.documents.remove({ projectId: project, name: 'a.scm' }, new Date())
    await vi.waitFor(() => { expect(tiles()[0].classList).toContain('stale') })
    askAgain()
    await areShown({ heading: ['ben', '', 'just now'], text: 'No files' })
    expect(tiles()[0].classList).not.toContain('stale')
  })

  test('says who has the file open', async () => {
    await save('starter', 'a.scm', 'one')
    const project = await begin('ben')
    await join('cleo', project)
    await start()
    const here = () => [...tiles()[0].querySelectorAll('[role=img]')]
      .map((dot) => dot.getAttribute('aria-label') === 'has this file open')
    await vi.waitFor(() => { expect(here()).toEqual([false, false]) })
    const cleo = await open('cleo', project, 'a.scm')
    await vi.waitFor(() => { expect(here()).toEqual([false, true]) })
    const ben = await open('ben', project, 'a.scm')
    await vi.waitFor(() => { expect(here()).toEqual([true, true]) })
    ben.provider.destroy()
    await vi.waitFor(() => { expect(here()).toEqual([false, true]) })
    cleo.provider.destroy()
    await vi.waitFor(() => { expect(here()).toEqual([false, false]) })
  })

  test('points out a group that has not edited anything for a while', async () => {
    await longAgo(async () => {
      await save(await begin('ben'), 'a.scm', 'one', 'ben')
      await begin('cleo')
    })
    await save(await begin('dan'), 'a.scm', 'one', 'dan')
    await start()
    await areShown(
      { heading: ['ben', 'a.scm', 'Quiet · 6 minutes ago'], text: 'one' },
      { heading: ['cleo', '', 'Quiet · no edits yet'], text: 'No files' },
      { heading: ['dan', 'a.scm', 'just now'], text: 'one' })
    expect(tiles().map((tile) => tile.classList.contains('quiet'))).toEqual([true, true, false])
    const summary = 'No edits in the last 5 minutes: ben. No edits yet: cleo.'
    expect(getAllByRole(document.body, 'status').map((part) => part.textContent))
      .toContain(summary)
  })

  test('is quiet by the clock of the server, not by that of the browser', async () => {
    await save(await begin('ben'), 'a.scm', 'one', 'ben')
    const describeLab = server.stores.labs.describe.bind(server.stores.labs)
    let ahead = 0
    vi.spyOn(server.stores.labs, 'describe').mockImplementation(async (which) => {
      const found = await describeLab(which)
      return { ...found, now: new Date(Date.parse(found.now) + ahead).toISOString() }
    })
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'just now'], text: 'one' })
    ahead = 6 * 60_000
    askAgain()
    await areShown({ heading: ['ben', 'a.scm', 'Quiet · 6 minutes ago'], text: 'one' })
  })

  test('says so if a file cannot be shown, and tries again', async () => {
    await save('starter', 'a.scm', new Uint8Array([0xff, 0xfe, 0x00]))
    const project = await begin('ben')
    const respond = globalThis.fetch
    const answers = [
      () => Promise.reject(new TypeError('Failed to fetch')),
      () => Promise.resolve(Response.json({ error: 'It broke' }, { status: 500 })),
    ]
    let answer = answers.shift()
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) =>
      answer !== undefined && input.endsWith('/files') ? answer() : respond(input, init))
    vi.spyOn(console, 'warn').mockReturnValue()
    await start()
    const heading = ['ben', '', 'no edits yet']
    await new Promise((resolve) => setTimeout(resolve, 100))
    // The page says that the server does not answer.
    await areShown({ heading, text: 'Opening…' })
    answer = answers.shift()
    askAgain()
    await areShown({ heading, text: 'This cannot be shown at the moment.' })
    answer = undefined
    askAgain()
    await areShown({ heading, text: 'a.scm cannot be shown.' })
    await save(project, 'a.scm', 'text now', 'ben')
    askAgain()
    await areShown({ heading: ['ben', 'a.scm', 'just now'], text: 'text now' })
  })

  test('does not wait for an answer that never comes', async () => {
    await save('starter', 'a.scm', 'one')
    await begin('ben')
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'], shouldAdvanceTime: true })
    const respond = globalThis.fetch
    const asked = vi.fn()
    vi.stubGlobal('fetch', (input: string, init?: RequestInit) => {
      if (!input.endsWith('/documents')) return respond(input, init)
      asked()
      return new Promise(() => undefined)
    })
    await start()
    await vi.waitFor(() => { expect(asked).toHaveBeenCalledOnce() })
    const heading = ['ben', '', 'no edits yet']
    await areShown({ heading, text: 'Opening…' })
    // It does not ask twice at once.
    askAgain()
    await vi.advanceTimersByTimeAsync(ANSWER_TIMEOUT_MS - 1000)
    expect(asked).toHaveBeenCalledOnce()
    await vi.advanceTimersByTimeAsync(1000)
    await areShown({ heading, text: 'This cannot be shown at the moment.' })
    vi.stubGlobal('fetch', respond)
    askAgain()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
  })

  test('does not wait for a file that does not open', async () => {
    await save('starter', 'a.scm', 'one')
    await begin('ben')
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'], shouldAdvanceTime: true })
    // As behind a proxy that lets a connection be made, and nothing through it.
    const attach = vi.spyOn(HocuspocusProvider.prototype, 'attach').mockReturnValue()
    const close = vi.spyOn(WatchedFile.prototype, 'close')
    await start()
    await vi.waitFor(() => { expect(attach).toHaveBeenCalledOnce() })
    const heading = ['ben', '', 'no edits yet']
    await areShown({ heading, text: 'Opening…' })
    await vi.advanceTimersByTimeAsync(OPEN_WITHIN_MS)
    await areShown({ heading, text: 'This cannot be shown at the moment.' })
    expect(close).toHaveBeenCalledOnce()
    attach.mockRestore()
    askAgain()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
  })
})

describe('the tiles', () => {
  test('come and go with the groups, and close their files', async () => {
    await save('starter', 'a.scm', 'one')
    const project = await begin('ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
    await begin('cleo')
    askAgain()
    await areShown(
      { heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' },
      { heading: ['cleo', 'a.scm', 'no edits yet'], text: 'one' })

    const close = vi.spyOn(WatchedFile.prototype, 'close')
    await server.stores.projects.remove(project)
    askAgain()
    await areShown({ heading: ['cleo', 'a.scm', 'no edits yet'], text: 'one' })
    expect(close).toHaveBeenCalledOnce()
    unmount?.()
    unmount = undefined
    expect(close).toHaveBeenCalledTimes(2)
  })

  test('leave nothing running once the page is closed', async () => {
    const sockets = noteSockets()
    vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] })
    await save('starter', 'a.scm', 'one')
    await begin('ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
    const sayHere = vi.spyOn(Awareness.prototype, 'setLocalState')
    // Or the connection would be taken for dead while nobody types.
    vi.advanceTimersByTime(SAY_HERE_MS)
    expect(sayHere).toHaveBeenCalled()
    unmount?.()
    unmount = undefined
    await vi.waitFor(() => {
      expect(sockets.map(({ readyState }) => readyState)).toEqual([WebSocket.CLOSED])
    })
    sayHere.mockClear()
    vi.advanceTimersByTime(SAY_HERE_MS)
    expect(sayHere).not.toHaveBeenCalled()
  })

  test('open no file for a group that goes meanwhile', async () => {
    await save('starter', 'a.scm', 'one')
    const project = await begin('ben')
    // The first tile waits for a connection, and the second for an answer.
    vi.stubGlobal('WebSocket', class { close() { /* It never was open. */ } })
    const attach = vi.spyOn(HocuspocusProvider.prototype, 'attach')
    const close = vi.spyOn(WatchedFile.prototype, 'close')
    await start()
    await vi.waitFor(() => { expect(attach).toHaveBeenCalledOnce() })
    let answerNow: (() => void) | undefined
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', async (input: string, init?: RequestInit) => {
      if (input.endsWith('/documents')) {
        await new Promise<void>((resolve) => { answerNow = resolve })
      }
      return respond(input, init)
    })
    await begin('cleo')
    askAgain()
    await vi.waitFor(() => { expect(answerNow).toBeDefined() })
    await server.stores.projects.remove(project)
    askAgain()
    await vi.waitFor(() => { expect(close).toHaveBeenCalled() })
    unmount?.()
    unmount = undefined
    answerNow?.()
    await new Promise((resolve) => setTimeout(resolve, 50))
    expect(attach).toHaveBeenCalledOnce()
  })

  test('are grey while there is no connection, and go on once there is', async () => {
    await save('starter', 'a.scm', 'one')
    const project = await begin('ben')
    const sockets = noteSockets()
    await start()
    await vi.waitFor(() => { expect(sockets.length).toBe(1) })
    const ben = await open('ben', project, 'a.scm')
    const isStale = (expected: boolean) => vi.waitFor(() => {
      expect(tiles()[0].classList.contains('stale')).toBe(expected)
      expect(queryByRole(tiles()[0], 'img', { name: 'has this file open' }) === null)
        .toBe(expected)
    }, { timeout: 10_000 })
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
    await isStale(false)
    sockets[0].close()
    await isStale(true)
    await isStale(false)
    ben.type('two')
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'two' })
  })

  test('are grey while the server does not answer the page', async () => {
    await save('starter', 'a.scm', 'one')
    await begin('ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
    vi.spyOn(console, 'warn').mockReturnValue()
    const respond = globalThis.fetch
    vi.stubGlobal('fetch', () => Promise.reject(new TypeError('Failed to fetch')))
    askAgain()
    await vi.waitFor(() => { expect(tiles()[0].classList).toContain('stale') })
    vi.stubGlobal('fetch', respond)
    askAgain()
    await vi.waitFor(() => { expect(tiles()[0].classList).not.toContain('stale') })
  })

  test('open a file again that the server had closed', async () => {
    await save('starter', 'a.scm', 'one')
    const project = await begin('ben')
    const ben = await open('ben', project, 'a.scm')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
    const { instructors } = server.stores.projects
    instructors.delete(USER)
    await vi.waitFor(() => { expect(tiles()[0].classList).toContain('stale') })
    ben.type('two')
    instructors.add(USER)
    askAgain()
    await vi.waitFor(() => { expect(tiles()[0].classList).not.toContain('stale') })
    await vi.waitFor(() => { expect(textOf(tiles()[0])).toBe('two') })
    ben.type('three')
    await vi.waitFor(() => { expect(textOf(tiles()[0])).toBe('three') }, { timeout: 3000 })
  })

  test('stay for as long as there is a connection', async () => {
    await begin('ben')
    await start()
    const list = vi.spyOn(server.stores.labs, 'describe')
    await vi.waitFor(() => { expect(tiles()[0].classList).not.toContain('stale') })
    for (let times = 1; times <= 5; times++) {
      askAgain()
      await vi.waitFor(() => { expect(list).toHaveBeenCalledTimes(times) })
      await new Promise((resolve) => setTimeout(resolve, 20))
    }
    expect(tiles().length).toBe(1)
  })

  test('can be a list instead, which the browser remembers', async () => {
    await save('starter', 'a.scm', 'one')
    await longAgo(async () => { await begin('ben') })
    await start()
    const heading = ['ben', 'a.scm', 'Quiet · no edits yet']
    await areShown({ heading, text: 'one' })
    const isPressed = () => ['Tiles', 'List'].map((name) =>
      button(name).getAttribute('aria-pressed'))
    expect(isPressed()).toEqual(['true', 'false'])
    button('List').click()
    await findByRole(document.body, 'table')
    expect([isPressed(), tiles()]).toEqual([['false', 'true'], []])
    expect(localStorage.getItem('scamper.labs.view')).toBe('list')
    // What needs a look is there in both.
    await says('No edits yet: ben.')
    button('Tiles').click()
    await areShown({ heading, text: 'one' })
  })

  test('have the page sign in again once the session has ended', async () => {
    await save('starter', 'a.scm', 'one')
    await begin('ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
    // It does not ask again by itself then.
    vi.spyOn(document, 'hidden', 'get').mockReturnValue(true)
    vi.stubGlobal('fetch', () =>
      Promise.resolve(Response.json({ error: 'Not signed in' }, { status: 401 })))
    server.user = 'signedOut'
    const dialog = await findByRole(
      document.body, 'dialog', { name: 'Sign in to Scamper' }, { timeout: 5000 })
    expect(dialog.textContent).toContain('Your session ended.')
  })
})

describe('there are no tiles, but a list,', () => {
  const isListed = async () => {
    const table = await findByRole(document.body, 'table')
    expect(table.textContent).toContain('ben')
    expect(tiles()).toEqual([])
    expect(queryByRole(document.body, 'button', { name: 'Tiles' })).toBeNull()
  }

  test('on a server that edits no files live', async () => {
    await server.stop()
    await startServer(false)
    await save('starter', 'a.scm', 'one')
    await begin('ben')
    await start()
    await says('This server does not edit files live at the moment, so there are no tiles. ' +
      'This list is up to date.')
    await isListed()
  })

  test('on a server that is started again without live editing', async () => {
    const project = await begin('ben')
    await save(project, 'a.scm', 'one', 'ben')
    await start()
    await areShown({ heading: ['ben', 'a.scm', 'just now'], text: 'one' })
    await server.switchOff()
    await vi.waitFor(() => {
      askAgain()
      expect(document.body.textContent).toContain('This server does not edit files live')
    }, { timeout: 10_000, interval: 200 })
    await isListed()
  })

  test('on a network that lets no live connection through, until one does', async () => {
    await save('starter', 'a.scm', 'one')
    await begin('ben')
    const Real = globalThis.WebSocket
    let isBlocked = true
    vi.stubGlobal('WebSocket', class extends Real {
      constructor(url: string) {
        super(isBlocked ? url.replace(/:\d+/, ':1') : url)
      }
    })
    await start()
    const list = vi.spyOn(server.stores.labs, 'describe')
    for (let times = 1; times <= 4; times++) {
      expect(document.body.textContent).not.toContain('This network')
      askAgain()
      await vi.waitFor(() => { expect(list).toHaveBeenCalledTimes(times) })
      await new Promise((resolve) => setTimeout(resolve, 20))
    }
    await says('This network lets no live connection through, so there are no tiles.')
    await isListed()
    isBlocked = false
    await areShown({ heading: ['ben', 'a.scm', 'no edits yet'], text: 'one' })
  }, 20_000)
})

test('the first program of a project comes before other texts', () => {
  expect(firstOf(['b.scm', 'a.txt', 'cat.png', 'a2.scm', '.hidden'])).toBe('a2.scm')
  expect(firstOf(['cat.png', 'b.txt', 'a.txt'])).toBe('a.txt')
  expect(firstOf(['cat.png'])).toBeUndefined()
})

test('a place that is not in the text is not marked', async () => {
  await save('starter', 'a.scm', 'one\ntwo')
  const project = await begin('ben')
  await save(project, 'a.scm', 'one\ntwo', 'ben')
  const other = textIn(new Y.Doc())
  other.insert(0, 'something else')
  const place = JSON.stringify(Y.createRelativePositionFromTypeIndex(other, 3))
  await server.stores.labStore.noteEdit(
    { projectId: project, userId: 'ben', at: new Date(), where: { file: 'a.scm', place } })
  await start()
  await areShown({ heading: ['ben', 'a.scm', 'just now'], text: 'one\ntwo' })
  expect(markedIn(tiles()[0])).toBeUndefined()
})
