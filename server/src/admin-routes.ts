import type { Person } from '../../src/fs/admin'
import { AccountProblem } from './accounts'
import { badRequest, field, methodNotAllowed, type ApiResponse } from './replies'
import type { Accounts } from './stores'

/** A request of an administrator, or of someone who is signed in and would like to be one. */
export interface AdminRequest {
  method: string
  /** What comes after `admin` in its address: nothing, or `/` and the rest. */
  path: string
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
  accounts: Accounts,
): Promise<ApiResponse> {
  const { method, path, isFromSite = false, userId } = request
  if (!(await accounts.isAdministrator(userId))) {
    return refused('Only an administrator can do that')
  }
  if (method !== 'GET' && !isFromSite) {
    return refused('Only a page of this server can ask for that')
  }

  const [part, ...rest] = path.slice(1).split('/').map(decodeURIComponent)
  return part === 'accounts' ? routeAccounts(request, rest, accounts) : NO_ENDPOINT
}

/**
 * Dispatches what is done with accounts.
 * @param path what comes after `accounts`
 */
async function routeAccounts(
  request: AdminRequest,
  path: string[],
  accounts: Accounts,
): Promise<ApiResponse> {
  const { method, body } = request

  switch (path.join('/')) {
    case '': {
      if (method === 'GET') return { status: 200, body: { accounts: await accounts.list() } }
      if (method !== 'POST') return methodNotAllowed(method)
      const people = peopleIn([body])
      if (people === undefined) return badRequest(NEEDS_PERSON)
      return unlessProblem(async () =>
        ({ status: 200, body: { password: await accounts.create(people[0]) } }))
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
      return id === undefined
        ? { status: 404, body: { error: 'There is no such account' } }
        : routeAccount(request, id, rest.join('/'), accounts)
    }
  }
}

/**
 * Dispatches what is done with the account `id`.
 * @param part what comes after that
 */
async function routeAccount(
  { method, body }: AdminRequest,
  id: string,
  part: string,
  accounts: Accounts,
): Promise<ApiResponse> {
  switch (part) {
    case '':
      if (method === 'GET') return { status: 200, body: await accounts.describe(id) }
      if (method === 'PATCH') {
        return unlessProblem(async () => {
          await accounts.rename(id, field(body, 'name') ?? '')
          return DONE
        })
      }
      if (method !== 'DELETE') return methodNotAllowed(method)
      if (await accounts.isAdministrator(id)) return ADMINISTRATOR
      await accounts.remove(id)
      return DONE

    case 'password':
      if (method !== 'POST') return methodNotAllowed(method)
      if (await accounts.isAdministrator(id)) return ADMINISTRATOR
      return { status: 200, body: { password: await accounts.resetPassword(id) } }

    case 'instructor':
      if (method !== 'PUT' && method !== 'DELETE') return methodNotAllowed(method)
      await accounts.setInstructor(id, method === 'PUT')
      return DONE

    case 'sessions':
      if (method !== 'DELETE') return methodNotAllowed(method)
      if (await accounts.isAdministrator(id)) return ADMINISTRATOR
      await accounts.signOut(id)
      return DONE

    default:
      return NO_ENDPOINT
  }
}

const DONE: ApiResponse = { status: 204 }

const NO_ENDPOINT: ApiResponse = { status: 404, body: { error: 'No such endpoint' } }

/** So nobody shuts out the other administrators, nor themselves. */
const ADMINISTRATOR: ApiResponse = {
  status: 409,
  body: { error: 'Only the scripts on the server do that to an administrator' },
}

function refused(error: string): ApiResponse {
  return { status: 403, body: { error } }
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
