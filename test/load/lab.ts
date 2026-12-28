// A class in one lab, to see how a server does with it (#904): pairs of students who type
// all at once, and an instructor who watches them all.
//
//   npm run load:lab -- [pairs] [keys] [minutes]
//
// where `keys` is how many each pair types in a second. It takes the test server, unless
// told otherwise. docs/testing.md says how, and what its numbers mean.

import { HocuspocusProvider, HocuspocusProviderWebsocket } from '@hocuspocus/provider'
import { WebSocket } from 'ws'
import * as Y from 'yjs'

import type { AccountEntry } from '../../src/fs/admin'
import type { LabDetail, LabEntry } from '../../src/fs/labs'
import type { ProjectEntry } from '../../src/fs/projects'
import type { ServerMessage } from '../../src/live/messages'
import { textIn } from '../../src/live/text'
import { testServer } from '../test-server'

/** Someone's address and password. */
type Account = [email: string, password: string]

/** A server, and who makes the students there, and runs their lab. */
interface Target {
  /** Where its pages are, and where this asks it. */
  origin: string
  address: string
  administrator: Account
  instructor: Account
}


/** @returns the server that the environment names, or else the test server */
function target(): Target {
  const { SCAMPER_URL: url, SCAMPER_EMAIL: email, SCAMPER_PASSWORD: password } = process.env
  if (url === undefined) {
    const { BETTER_AUTH_URL: origin = '', WEB_PORT: web } = testServer()
    return {
      origin,
      // Behind what has its certificate.
      address: `http://${web}`,
      administrator: ['admin@example.edu', 'admin'],
      instructor: ['instructor@example.edu', 'instructor'],
    }
  }
  if (email === undefined || password === undefined) {
    throw new Error('Set SCAMPER_EMAIL and SCAMPER_PASSWORD too (see docs/testing.md)')
  }
  const { origin } = new URL(url)
  return {
    origin, address: origin, administrator: [email, password], instructor: [email, password],
  }
}

const [pairs = 30, keys = 2, minutes = 1] = process.argv.slice(2).map(Number)
const { origin, address, ...accounts } = target()
const API = `${address}/api/v1`

/** A program as long as that of a real lab. */
const PROGRAM = Array.from({ length: 30 }, (_, i) =>
  `(define sum-${i}\n  (lambda (lst)\n    (if (null? lst)\n        0\n` +
  `        (+ (car lst) (sum-${i} (cdr lst))))))\n`).join('\n')

/** How often the IDE says that it is here, and the page of a lab asks for its groups. */
const SAY_HERE_MS = 15_000
const ASK_AGAIN_MS = 3000

/** How long a file may take to open. */
const OPEN_WITHIN_MS = 30_000

/** How long each thing took, in milliseconds. */
const times = {
  starting: [] as number[],
  toPartner: [] as number[],
  toInstructor: [] as number[],
  toDatabase: [] as number[],
  groups: [] as number[],
}

function report(what: string, all: number[]) {
  all.sort((a, b) => a - b)
  const within = (part: number) => `${Math.round(all[Math.floor(part * (all.length - 1))])} ms`
  console.log(`${what}: half in ${within(0.5)}, 99% in ${within(0.99)}, the slowest in ${within(1)}`)
}

const wait = (ms: number) => new Promise((resolve) => setTimeout(resolve, ms))

async function timed<T>(all: number[], work: Promise<T>): Promise<T> {
  const start = performance.now()
  const result = await work
  all.push(performance.now() - start)
  return result
}

/** Someone who is signed in. */
class Person {
  private constructor(private readonly cookie: string) {}

  static async signIn([email, password]: Account): Promise<Person> {
    const response = await fetch(`${address}/api/auth/sign-in/email`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json', Origin: origin },
      body: JSON.stringify({ email, password }),
    })
    if (!response.ok) throw new Error(`${email} could not sign in: ${await response.text()}`)
    const cookies = response.headers.getSetCookie().map((cookie) => cookie.split(';')[0])
    return new Person(cookies.join('; '))
  }

  async ask<T>(method: string, path: string, body?: object): Promise<T> {
    const response = await fetch(`${API}${path}`, {
      method,
      headers: { cookie: this.cookie, Origin: origin, 'Content-Type': 'application/json' },
      body: body && JSON.stringify(body),
    })
    if (!response.ok) throw new Error(`${method} ${path}: ${response.status} ${await response.text()}`)
    return (response.status === 204 ? undefined : await response.json()) as T
  }

  /** Deletes their labs and projects that are called what this calls them. */
  async deleteLab(): Promise<void> {
    const { labs } = await this.ask<{ labs: LabEntry[] }>('GET', '/labs')
    for (const { id, name, isOwner } of labs) {
      if (isOwner && name === NAME) await this.ask('DELETE', `/labs/${id}`)
    }
    const { projects } = await this.ask<{ projects: ProjectEntry[] }>('GET', '/projects')
    for (const { id, name, role } of projects) {
      if (role === 'owner' && name === NAME) await this.ask('DELETE', `/projects/${id}`)
    }
  }

  async saveProgram(project: string): Promise<void> {
    const saved = await fetch(`${API}/projects/${project}/fs/files/lab.scm`, {
      method: 'PUT',
      headers: {
        cookie: this.cookie, 'Content-Type': 'application/octet-stream', 'Scamper-Client': 'load',
      },
      body: PROGRAM,
    })
    if (!saved.ok) throw new Error(`Saving the starter: ${saved.status}`)
  }

  /** @param query what the page shows, as in the address of its socket */
  connect(query: string): HocuspocusProviderWebsocket {
    const headers = { cookie: this.cookie, origin }
    return new HocuspocusProviderWebsocket({
      url: `${address.replace(/^http/, 'ws')}/api/v1/live?${query}`,
      WebSocketPolyfill: class extends WebSocket {
        constructor(url: string) { super(url, { headers }) }
      },
    })
  }
}

/** Opens a file. Resolves once its text is there. */
async function open(socket: HocuspocusProviderWebsocket, doc: string): Promise<HocuspocusProvider> {
  const provider = new HocuspocusProvider({ websocketProvider: socket, name: doc })
  provider.attach()
  await new Promise<void>((resolve, reject) => {
    provider.on('synced', () => { resolve() })
    provider.on('authenticationFailed', () => { reject(new Error('A file did not open')) })
    setTimeout(() => { reject(new Error('A file took too long to open')) }, OPEN_WITHIN_MS)
  })
  return provider
}

/** The keys of one student that have not arrived somewhere yet. */
class Underway {
  private keys: { clock: number; since: number }[] = []

  /** @param all where to note how long each took */
  constructor(private readonly all: number[]) {}

  get count(): number { return this.keys.length }

  /** @param clock how many edits the student has made with it, as Yjs counts them */
  add(clock: number) { this.keys.push({ clock, since: performance.now() }) }

  /** Says that what the student had done by `clock` is there. */
  arrived(clock = 0) {
    const now = performance.now()
    this.all.push(...this.keys.filter((key) => key.clock <= clock).map(({ since }) => now - since))
    this.keys = this.keys.filter((key) => key.clock > clock)
  }
}

/** A student's page, on which they type. */
class Typist {
  private readonly text: Y.Text
  private at = 0
  private typed = 0
  private readonly underway: Underway[] = []

  constructor(private readonly page: HocuspocusProvider) {
    this.text = textIn(page.document)
    const stored = this.sentTo(times.toDatabase)
    page.on('stateless', ({ payload }: { payload: string }) => {
      const message = JSON.parse(payload) as ServerMessage
      if (message.is !== 'stored') return
      const snapshot = Y.decodeSnapshot(Buffer.from(message.snapshot, 'base64'))
      stored.arrived(snapshot.sv.get(page.document.clientID))
    })
  }

  private sentTo(all: number[]): Underway {
    const keys = new Underway(all)
    this.underway.push(keys)
    return keys
  }

  /** Has `all` note how long each key takes to `other`, which has the same file open. */
  watchedBy(other: HocuspocusProvider, all: number[]) {
    const keys = this.sentTo(all)
    const { clientID } = this.page.document
    other.document.on('update', () => { keys.arrived(Y.getState(other.document.store, clientID)) })
  }

  /** @returns how many keys have not arrived everywhere yet */
  get missing(): number { return Math.max(...this.underway.map(({ count }) => count)) }

  /** Types one key, and goes elsewhere after every thirtieth. */
  type() {
    if (this.typed++ % 30 === 0) this.at = Math.floor(Math.random() * this.text.length)
    const at = Math.min(this.at, this.text.length)
    this.text.insert(at, 'abcdef gh()\n'[this.typed % 12])
    this.at = at + 1
    const { clientID, store } = this.page.document
    for (const keys of this.underway) keys.add(Y.getState(store, clientID))
    // As the editor does, for the others to see where one is.
    const place: unknown = Y.relativePositionToJSON(Y.createRelativePositionFromTypeIndex(this.text, this.at))
    this.page.setAwarenessField('cursor', { anchor: place, head: place })
  }

  /** Says that this page is here, as the IDE does. */
  sayHere() { this.page.awareness?.setLocalState(this.page.awareness.getLocalState() ?? {}) }
}

/** Has two students start `lab` together. @returns the id of their project */
async function start(lab: LabEntry, first: Person, second: Person): Promise<string> {
  const { id } = await first.ask<{ id: string }>('POST', '/labs/start', { link: lab.link })
  const { links } = await first.ask<{ links: { edit: string } }>(
    'PUT', `/projects/${id}/sharing/links/edit`)
  await second.ask('POST', '/projects/join', { link: links.edit })
  return id
}

/** Has the students of `project` open their file. */
async function sitDown(project: string, students: Person[]): Promise<Typist[]> {
  const { docId } = await students[0].ask<{ docId: string }>(
    'POST', `/projects/${project}/documents`, { name: 'lab.scm' })
  const pages = await Promise.all(students.map((student) =>
    open(student.connect(`project=${project}`), docId)))
  const typists = pages.map((page) => new Typist(page))
  typists.forEach((typist, i) => { typist.watchedBy(pages[1 - i], times.toPartner) })
  return typists
}

/**
 * What the lab is called, and the project that it starts from. All that the instructor has
 * of this name is deleted, so it is one that nobody gives to anything else.
 */
const NAME = 'npm run load:lab'

/** The addresses of the students, which nobody else has. */
const isStudent = (email: string) => /^load-\d+@example\.edu$/.test(email)

const administrator = await Person.signIn(accounts.administrator)
const instructor = await Person.signIn(accounts.instructor)

/** Deletes all that this makes, also that of a run that was stopped. */
async function tidyUp(): Promise<void> {
  await instructor.deleteLab()
  const { accounts: all } =
    await administrator.ask<{ accounts: AccountEntry[] }>('GET', '/admin/accounts')
  // One after the other, since the database refuses some of many at once.
  for (const { id } of all.filter(({ email }) => isStudent(email))) {
    await administrator.ask('DELETE', `/admin/accounts/${id}`)
  }
}

/** Makes the account of a student, and signs in with it. */
async function makeStudent(i: number): Promise<Person> {
  const email = `load-${i}@example.edu`
  const { password } = await administrator.ask<{ password: string }>(
    'POST', '/admin/accounts', { name: `Student ${i}`, email })
  return Person.signIn([email, password])
}

const pairsOf = <T>(all: T[]) => Array.from({ length: pairs }, (_, i) => all.slice(2 * i, 2 * i + 2))

await tidyUp()
try {
  const students =
    await Promise.all(Array.from({ length: 2 * pairs }, (_, i) => makeStudent(i + 1)))
  console.log(`${accounts.instructor[0]} can watch the lab "${NAME}" at ${origin}/labs.html`)
  const starter = await instructor.ask<{ id: string }>('POST', '/projects', { name: NAME })
  await instructor.saveProgram(starter.id)
  const lab = await instructor.ask<LabEntry>('POST', '/labs', { name: NAME, starter: starter.id })
  const projects = await Promise.all(pairsOf(students).map(([first, second]) =>
    timed(times.starting, start(lab, first, second))))
  report(`${pairs} pairs started at once`, times.starting)
  const typists = (await Promise.all(projects.map((project, i) =>
    sitDown(project, pairsOf(students)[i])))).flat()

  // The page of the lab, with a tile for each pair.
  const watching = instructor.connect(`lab=${lab.id}`)
  const askForGroups = () =>
    timed(times.groups, instructor.ask<LabDetail>('GET', `/labs/${lab.id}`))
  for (const [i, project] of projects.entries()) {
    const { docId } = await instructor.ask<{ docId: string }>(
      'POST', `/projects/${project}/documents`, { name: 'lab.scm' })
    const tile = await open(watching, docId)
    for (const typist of pairsOf(typists)[i]) typist.watchedBy(tile, times.toInstructor)
  }
  const timers = [
    setInterval(() => {
      askForGroups().catch((error: unknown) => {
        console.error(error)
        process.exitCode = 1
      })
    }, ASK_AGAIN_MS),
    setInterval(() => { for (const typist of typists) typist.sayHere() }, SAY_HERE_MS),
  ]

  console.log(`They type for ${minutes} minutes, ${keys} keys a second each pair...`)
  await Promise.all(typists.map(async (typist) => {
    await wait(Math.random() * 1000)
    const typing = setInterval(() => { typist.type() }, 2000 / keys)
    await wait(minutes * 60_000)
    clearInterval(typing)
  }))
  // Time enough for the last key to be stored.
  await wait(10_000)
  for (const timer of timers) clearInterval(timer)

  report('A key reached the partner', times.toPartner)
  report('A key reached the instructor', times.toInstructor)
  report('A key was in the database', times.toDatabase)
  report('The groups of the lab were there', times.groups)
  const missing = typists.reduce((sum, typist) => sum + typist.missing, 0)
  console.log(missing === 0 ? 'Every key arrived.' : `${missing} keys did not arrive.`)
  if (missing > 0) process.exitCode = 1
} finally {
  await tidyUp()
}
// Or the sockets would keep it going.
process.exit()
