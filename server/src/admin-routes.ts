import { version } from '../package.json'
import type { LogQuery, Overview, Person } from '../../src/fs/admin'
import type { AccountProjects } from './account-projects'
import { AccountProblem, isPlainLine } from './accounts'
import { badRequest, field, methodNotAllowed, type ApiResponse } from './replies'
import type { Stores } from './stores'

/** What administrators do something with. */
type Administered = Pick<Stores, 'accounts' | 'accountProjects' | 'log'>

/** A request of an administrator, or of someone who is signed in and would like to be one. */
export interface AdminRequest {
  method: string
  /** What comes after `admin` in its address: nothing, or `/` and the rest. */
  path: string
  query?: URLSearchParams
  body?: unknown
  /** As in `ApiRequest`. */
  isFromSite?: boolean
  userId: string
}

/**
 * Dispatches what administrators do (#920). For anyone else, all of it is a 403. So is
 * every change that a page of another site asks for, with an administrator's cookie.
 */
export async function routeAdmin(
  request: AdminRequest,
  stores: Stores,
): Promise<ApiResponse> {
  const { method, path, query, isFromSite = false, userId } = request
  const { accounts, log } = stores
  if (!(await accounts.isAdministrator(userId))) {
    return refused('Only an administrator can do that')
  }
  if (method !== 'GET' && !isFromSite) {
    return refused('Only a page of this server can ask for that')
  }

  const [part, ...rest] = path.slice(1).split('/').map(decodeURIComponent)
  if (part === 'accounts') return routeAccounts(request, rest, stores)

  switch ([part, ...rest].join('/')) {
    case 'overview':
      if (method !== 'GET') return methodNotAllowed(method)
      return { status: 200, body: await overviewOf(stores) }

    case 'log': {
      if (method !== 'GET') return methodNotAllowed(method)
      const asked = logQueryIn(query ?? new URLSearchParams())
      return asked === undefined
        ? badRequest('`since` and `before` have to be times, and `beforeId` a number')
        : { status: 200, body: await log.list(asked) }
    }

    case 'database/copy':
      return method === 'POST'
        ? unlessProblem(() => copyDatabase(request, stores))
        : methodNotAllowed(method)

    case 'notice':
      return routeNotice(request, stores)

    default:
      return NO_ENDPOINT
  }
}

const overviewOf = async ({ census, peopleHere }: Stores): Promise<Overview> => ({
  version,
  startedAt: new Date(performance.timeOrigin).toISOString(),
  people: peopleHere?.() ?? 0,
  ...await census(),
})

/**
 * Answers with a copy of the whole database, for an administrator who types their password
 * once more. So nobody gets one who only finds their page open.
 * @throws AccountProblem if they have to wait first, after too many wrong ones
 */
async function copyDatabase(
  { body, userId }: AdminRequest,
  { accounts, copies, log }: Stores,
): Promise<ApiResponse> {
  if (copies === undefined) return conflict('This server has no database')
  const password = field(body, 'password')
  if (password === undefined) return badRequest('needs a string `password`')
  if (!(await accounts.hasPassword(userId, password))) {
    return badRequest('That is not your password.')
  }

  const gzip = await copies.begin()
  if (gzip === undefined) {
    return conflict('Someone is downloading a copy already. Try again once they have it.')
  }
  // Not once they have it, since most of it is enough to know much.
  await log.note({ kind: 'database-copied', actorId: userId })
  return { status: 200, gzip }
}

/** The longest notice. The page allows no more either. */
const MAX_NOTICE = 200

/** @returns whether `time` is one at all, and in the next year */
function isWithinYear(time: Date): boolean {
  const left = time.getTime() - Date.now()
  return left > 0 && left < 365 * 24 * 60 * 60 * 1000
}

/** Sets the notice for everyone, or takes it away. Everyone reads it from `/health`. */
async function routeNotice(
  { method, body, userId }: AdminRequest,
  { notices, log }: Stores,
): Promise<ApiResponse> {
  if (method === 'DELETE') {
    const last = await notices.current()
    if (last === undefined) return DONE
    await notices.remove()
    await log.note({ kind: 'notice-removed', actorId: userId, detail: last.text })
    return DONE
  }
  if (method !== 'PUT') return methodNotAllowed(method)

  const text = field(body, 'text')?.replace(/\s+/g, ' ').trim() ?? ''
  if (text === '' || text.length > MAX_NOTICE) {
    return badRequest(`A notice has to be 1 to ${MAX_NOTICE.toString()} characters long.`)
  }
  if (!isPlainLine(text)) return badRequest('A notice cannot have hidden characters in it.')
  const { endsAt = null } = body as { endsAt?: string | null }
  const end = endsAt === null ? null : new Date(endsAt)
  if (end !== null && !isWithinYear(end)) {
    return badRequest('A notice can only end within a year from now.')
  }
  await notices.set(text, end)
  await log.note({ kind: 'notice-set', actorId: userId, detail: text })
  return DONE
}

/** @returns what `query` asks of the log, or undefined if that makes no sense */
function logQueryIn(query: URLSearchParams): LogQuery | undefined {
  const [kinds, person, since, at, id] = [
    query.getAll('kind'), query.get('person'), query.get('since'), query.get('before'),
    query.get('beforeId'),
  ]
  const areTimes = [since, at].every((time) => time === null || !Number.isNaN(Date.parse(time)))
  if (!areTimes || (at === null) !== (id === null) || !Number.isSafeInteger(Number(id))) {
    return undefined
  }
  return {
    kinds: kinds.length === 0 ? undefined : kinds,
    person: person ?? undefined,
    since: since ?? undefined,
    before: at === null ? undefined : { at, id: Number(id) },
  }
}

/**
 * Dispatches what is done with accounts.
 * @param path what comes after `accounts`
 */
async function routeAccounts(
  request: AdminRequest,
  path: string[],
  stores: Administered,
): Promise<ApiResponse> {
  const { method, body, userId } = request
  const { accounts } = stores

  switch (path.join('/')) {
    case '': {
      if (method === 'GET') return { status: 200, body: { accounts: await accounts.list() } }
      if (method !== 'POST') return methodNotAllowed(method)
      const people = peopleIn([body])
      if (people === undefined) return badRequest(NEEDS_PERSON)
      return unlessProblem(async () =>
        ({ status: 200, body: { password: await accounts.create(people[0], userId) } }))
    }

    // The ids of accounts are longer, so none is called that, nor like the next one.
    case 'check': {
      if (method !== 'POST') return methodNotAllowed(method)
      const people = peopleIn((body as { people?: unknown } | undefined)?.people)
      return people === undefined
        ? badRequest(`each of \`people\` ${NEEDS_PERSON}`)
        : { status: 200, body: { problems: await accounts.problemsWith(people) } }
    }

    case 'deletion': {
      if (method !== 'POST') return methodNotAllowed(method)
      const { ids } = (body ?? {}) as { ids?: unknown }
      return isListOfStrings(ids) && ids.length > 0
        ? { status: 200, body: await accounts.deletionOf(ids) }
        : badRequest('`ids` has to be a list of accounts')
    }

    default: {
      const [asked, ...rest] = path
      const id = await accounts.idOf(asked)
      if (id === undefined) return { status: 404, body: { error: 'There is no such account' } }
      return rest[0] === 'projects'
        ? routeProjects(request, id, rest.slice(1), stores.accountProjects)
        : routeAccount(request, id, rest.join('/'), stores)
    }
  }
}

/**
 * Dispatches what is done with the account `id`.
 * @param part what comes after that
 */
async function routeAccount(
  { method, body, userId }: AdminRequest,
  id: string,
  part: string,
  { accounts, accountProjects }: Administered,
): Promise<ApiResponse> {
  switch (part) {
    case '':
      if (method === 'GET') return { status: 200, body: await accounts.describe(id) }
      if (method === 'PATCH') {
        return unlessProblem(async () => {
          await accounts.rename(id, field(body, 'name') ?? '', userId)
          return DONE
        })
      }
      if (method !== 'DELETE') return methodNotAllowed(method)
      if (await accounts.isAdministrator(id)) return ADMINISTRATOR
      await accounts.remove(id, userId)
      return DONE

    // Whoever does not know their new one cannot sign in either.
    case 'email':
      if (method !== 'PUT') return methodNotAllowed(method)
      if (await accounts.isAdministrator(id)) return ADMINISTRATOR
      return unlessProblem(async () => {
        await accounts.changeAddress(id, field(body, 'email') ?? '', userId)
        return DONE
      })

    case 'password':
      if (method !== 'POST') return methodNotAllowed(method)
      if (await accounts.isAdministrator(id)) return ADMINISTRATOR
      return { status: 200, body: { password: await accounts.resetPassword(id, userId) } }

    case 'instructor':
      if (method !== 'PUT' && method !== 'DELETE') return methodNotAllowed(method)
      await accounts.setInstructor(id, method === 'PUT', userId)
      return DONE

    case 'sessions':
      if (method !== 'DELETE') return methodNotAllowed(method)
      if (await accounts.isAdministrator(id)) return ADMINISTRATOR
      await accounts.signOut(id, userId)
      return DONE

    // The page makes it, with the files that it then asks for.
    case 'zip':
      if (method !== 'POST') return methodNotAllowed(method)
      return { status: 200, body: { projects: await accountProjects.takeAll(userId, id) } }

    default:
      return NO_ENDPOINT
  }
}

/**
 * Dispatches what is asked about the projects of the account `ownerId`, which are only to
 * look at. Below the address of each, its files are where `ServerFileSystem` looks for them.
 * @param path what comes after `projects`
 */
async function routeProjects(
  { method, userId }: AdminRequest,
  ownerId: string,
  path: string[],
  projects: AccountProjects,
): Promise<ApiResponse> {
  const [projectId, ...rest] = path
  if (path.length > 0 && (rest[0] !== 'fs' || rest[1] !== 'files')) return NO_ENDPOINT
  if (method !== 'GET') return methodNotAllowed(method)

  switch (path.length) {
    case 0:
      return { status: 200, body: { projects: await projects.list(ownerId) } }

    case 3: {
      const files = await projects.filesOf(userId, ownerId, projectId)
      return files === undefined ? NOT_THERE : { status: 200, body: { files } }
    }

    case 4: {
      const bytes = await projects.read(userId, ownerId, { projectId, name: rest[2] })
      return bytes === undefined ? NOT_THERE : { status: 200, bytes }
    }

    default:
      return NO_ENDPOINT
  }
}

const DONE: ApiResponse = { status: 204 }

const NOT_THERE: ApiResponse = { status: 404, body: { error: 'That is not there any more' } }

const NO_ENDPOINT: ApiResponse = { status: 404, body: { error: 'No such endpoint' } }

/** So nobody shuts out the other administrators, nor themselves. */
const ADMINISTRATOR = conflict('Only the scripts on the server do that to an administrator')

function refused(error: string): ApiResponse {
  return { status: 403, body: { error } }
}

function conflict(error: string): ApiResponse {
  return { status: 409, body: { error } }
}

/** Does `action`, and says why if there can be no account like that. */
async function unlessProblem(action: () => Promise<ApiResponse>): Promise<ApiResponse> {
  try {
    return await action()
  } catch (error) {
    if (!(error instanceof AccountProblem)) throw error
    const { message, existingId } = error
    return existingId === undefined
      ? badRequest(message)
      : { status: 409, body: { error: message, existingId } }
  }
}

const NEEDS_PERSON = 'needs a string `name` and `email`'

/** @returns the people in `body`, or undefined if that is no list of them */
function peopleIn(body: unknown): Person[] | undefined {
  if (!Array.isArray(body)) return undefined
  const people: Person[] = []
  for (const each of body) {
    const [name, email] = [field(each, 'name'), field(each, 'email')]
    if (name === undefined || email === undefined) return undefined
    people.push({ name, email })
  }
  return people
}

function isListOfStrings(value: unknown): value is string[] {
  return Array.isArray(value) && value.every((each) => typeof each === 'string')
}
