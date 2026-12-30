// What the tests do with the test server that is not on a page: its accounts, its API, and
// the scripts of its administrator. scripts/server/test-server starts it.

import { execFile } from 'node:child_process'
import { randomInt } from 'node:crypto'
import { promisify } from 'node:util'
import { request, type APIRequestContext } from 'playwright'
import { expect } from 'vitest'

import type { ProjectEntry } from '../../src/fs/projects'

export const SCAMPER_URL = process.env.SCAMPER_URL ?? ''
const API = `${SCAMPER_URL}/api/v1`
export const PROJECTS_URL = `${API}/projects`
export const LABS_URL = `${API}/labs`
export const ADMIN_URL = `${API}/admin`

/** Which of the files that run at once this is, from 1. */
const WORKER = Number(process.env.VITEST_POOL_ID)

/**
 * @param n 1 to 4
 * @returns the name of a student whom no other file has while this one runs. Each file
 *          finds their account as it was at first, except for the versions of files.
 */
export const student = (n: 1 | 2 | 3 | 4): string => `user${4 * (WORKER - 1) + n}`

/** These two are the same in all files, also in those that run at once. */
export const INSTRUCTOR = 'instructor'
export const ADMINISTRATOR = 'admin'

/** @returns the address that someone signs in with */
export const addressOf = (name: string): string => `${name}@example.edu`

/** Someone who is signed in, on a page or without one. */
export interface Person { request: APIRequestContext }

/** Whoever asks for a change has to come from a page of the site. */
const FROM_PAGE = { origin: SCAMPER_URL }

/** Where this file signs in from, since the server takes only so many from one address. */
const ADDRESS = `203.0.113.${randomInt(100, 255)}`

/**
 * Signs in without a page.
 * @param from the address that they seem to be at
 * @returns the status of the answer
 */
export async function signInWith(
  asker: APIRequestContext,
  name: string,
  password = name,
  from = ADDRESS,
): Promise<number> {
  const answer = await asker.post(`${SCAMPER_URL}/api/auth/sign-in/email`, {
    // Two protocols are what a chain of proxies may send (#861).
    headers: { ...FROM_PAGE, 'X-Forwarded-For': from, 'X-Forwarded-Proto': 'https,http' },
    data: { email: addressOf(name), password },
  })
  return answer.status()
}

/** @returns someone who has no page. Without a name, they are not signed in. */
export async function personWithoutPage(name?: string, password = name): Promise<Person> {
  const person = { request: await request.newContext({ ignoreHTTPSErrors: true }) }
  if (name !== undefined) expect(await signInWith(person.request, name, password)).toBe(200)
  return person
}

/** Asks the server something. @returns its answer, which has to be a good one */
export async function ask<T>(
  { request }: Person, method: string, url: string, data?: object,
): Promise<T> {
  const answer = await request.fetch(url, { method, data, headers: FROM_PAGE })
  if (!answer.ok()) {
    throw new Error(`${method} ${url}: ${answer.status()} ${await answer.text()}`)
  }
  return (answer.status() === 204 ? undefined : await answer.json()) as T
}

/** @returns the address of the files in someone's Scratch, unless a project is given */
export const filesUrl = async (person: Person, project?: string): Promise<string> =>
  `${PROJECTS_URL}/${project ?? await scratchOf(person)}/fs/files`

/** @returns the address of a file there */
export const fileUrl = async (person: Person, name: string, project?: string): Promise<string> =>
  `${await filesUrl(person, project)}/${encodeURIComponent(name)}`

/** Saves something as a file. @returns the status of the answer */
export async function save(
  { request }: Person, url: string, data: string | Buffer, headers: Record<string, string> = {},
): Promise<number> {
  const answer = await request.put(url, {
    headers: { ...FROM_PAGE, 'Content-Type': 'application/octet-stream', ...headers },
    data,
  })
  return answer.status()
}

/** Makes a file, in place of any that has its name. */
export async function putFile(
  person: Person, name: string, data: string, project?: string,
): Promise<void> {
  const url = await fileUrl(person, name, project)
  await person.request.delete(url)
  expect(await save(person, url, data)).toBe(204)
}

/** Deletes files of Scratch, if they are there. */
export async function removeFiles(person: Person, ...names: string[]): Promise<void> {
  for (const name of names) await person.request.delete(await fileUrl(person, name))
}

/** @returns what the file `name` has in it, or null if there is none */
export async function storedIn(
  person: Person, name: string, project?: string,
): Promise<string | null> {
  const answer = await person.request.get(await fileUrl(person, name, project))
  return answer.ok() ? answer.text() : null
}

/** @returns the id of someone's Scratch project */
export async function scratchOf(person: Person): Promise<string> {
  return (await projectsOf(person)).find(({ isScratch }) => isScratch)?.id ?? 'none'
}

const projectsOf = async (person: Person): Promise<ProjectEntry[]> =>
  (await ask<{ projects: ProjectEntry[] }>(person, 'GET', PROJECTS_URL)).projects

/** Makes a project with `files`, by their names. @returns its id */
export async function makeProject(
  owner: Person, name: string, files: Record<string, string> = {},
): Promise<string> {
  const { id } = await ask<{ id: string }>(owner, 'POST', PROJECTS_URL, { name })
  for (const [file, data] of Object.entries(files)) await putFile(owner, file, data, id)
  return id
}

/** Has `partner` join a project by a link that its owner makes. */
export async function shareWith(
  partner: Person, owner: Person, project: string, access: 'edit' | 'view' = 'edit',
): Promise<void> {
  const { links } = await ask<{ links: Record<string, string> }>(
    owner, 'PUT', `${PROJECTS_URL}/${project}/sharing/links/${access}`)
  await ask(partner, 'POST', `${PROJECTS_URL}/join`, { link: links[access] })
}

/** Deletes a project, if it is there, also if others have it. */
export async function removeProject({ request }: Person, id: string): Promise<void> {
  await request.delete(`${PROJECTS_URL}/${id}/sharing`)
  await request.delete(`${PROJECTS_URL}/${id}`)
}

/** What test-content.mjs makes for everyone. */
const FIRST_PROJECTS = ['Showcase', 'Word Count', 'Homework']

/** Deletes whatever tests have made in the account of a student. */
export async function clear(person: Person): Promise<void> {
  for (const { id, name, role, isScratch } of await projectsOf(person)) {
    if (role === 'owner' && !isScratch && !FIRST_PROJECTS.includes(name)) {
      await removeProject(person, id)
    }
  }
  const { files } = await ask<{ files: { name: string }[] }>(
    person, 'GET', await filesUrl(person))
  await removeFiles(person, ...files.map(({ name }) => name))
}

/** Has an administrator make an account. @returns its password */
export async function makeAccount(
  administrator: Person, account: { name: string; email: string },
): Promise<string> {
  await removeAccounts(administrator, account.email)
  const { password } =
    await ask<{ password: string }>(administrator, 'POST', `${ADMIN_URL}/accounts`, account)
  return password
}

/** Has an administrator delete the accounts with these addresses, if they are there. */
export async function removeAccounts(administrator: Person, ...emails: string[]): Promise<void> {
  const { accounts } = await ask<{ accounts: { id: string; email: string }[] }>(
    administrator, 'GET', `${ADMIN_URL}/accounts`)
  for (const { id } of accounts.filter(({ email }) => emails.includes(email))) {
    await ask(administrator, 'DELETE', `${ADMIN_URL}/accounts/${id}`)
  }
}

/** Runs a program on the test server's stack. See `script`. */
async function run(program: string, args: string[], input: string): Promise<string> {
  const running = promisify(execFile)(program, args, {
    env: { ...process.env, SCAMPER_STACK: 'test' }, maxBuffer: 64 * 1024 * 1024,
  })
  // One that reads none of it may have ended before it is written.
  running.child.stdin?.on('error', () => undefined).end(input)
  return (await running).stdout
}

/**
 * Runs one of scripts/server on the test server.
 * @param input what is typed into it
 * @returns what it prints. If it fails, this does too, with its status as the `code`.
 */
export const script = (name: string, args: string[] = [], input = ''): Promise<string> =>
  run(`scripts/server/${name}`, args, input)

/** Runs bash with what is in scripts/server/lib.sh. @returns what that prints */
export const inStack = async (line: string, input = '', ...args: string[]): Promise<string> =>
  (await run('bash', ['-c', `source scripts/server/lib.sh; ${line}`, 'bash', ...args], input))
    .trim()

/** @returns what the database answers to a query */
export const askDatabase = (query: string): Promise<string> =>
  inStack('ask_database "$1"', '', query)
