import type { Labs } from './labs'
import {
  badRequest,
  field,
  methodNotAllowed,
  nameIn,
  NEEDS_NAME,
  type ApiResponse,
} from './replies'

/** A request about labs, from someone who is signed in. */
export interface LabRequest {
  method: string
  /** What comes after `labs` in its address: nothing, or `/` and the rest. */
  path: string
  body: unknown
  userId: string
}

/** Dispatches what is done with labs (#904). */
export async function routeLabs(request: LabRequest, labs: Labs): Promise<ApiResponse> {
  const { method, path, body, userId } = request

  if (path === '') {
    if (method === 'GET') {
      const isInstructor = await labs.isInstructor(userId)
      return { status: 200, body: { isInstructor, labs: await labs.list(userId) } }
    }
    if (method !== 'POST') return methodNotAllowed(method)

    const [name, starter] = [nameIn(body), starterIn(body)]
    if (name === undefined) return badRequest(NEEDS_NAME)
    if (starter === 'malformed') return badRequest(NEEDS_STARTER)
    if (!(await labs.isInstructor(userId))) return refused('Only an instructor can make a lab')
    const made = await labs.create(userId, name, starter?.id ?? null)
    return made === undefined ? NO_STARTER : { status: 200, body: made }
  }

  if (path === '/link' || path === '/start') {
    if (method !== 'POST') return methodNotAllowed(method)
    const link = field(body, 'link')
    if (link === undefined) return badRequest('following a link needs a string `link` field')
    const answer = path === '/link'
      ? await labs.invitation(userId, link)
      : await labs.start(userId, link)
    return answer === undefined
      ? { status: 404, body: { error: 'That link leads nowhere' } }
      : { status: 200, body: answer }
  }

  const [id, ...rest] = path.slice(1).split('/').map(decodeURIComponent)
  const lab = await labs.find(userId, id)
  if (lab === undefined) return noLab(id)

  if (rest.length === 0 && method === 'GET') {
    return { status: 200, body: await labs.describe(lab) }
  }
  const isToLeave = method === 'DELETE' && rest.join('/') === `staff/${userId}`
  return lab.isOwner || isToLeave
    ? changeLab(request, id, rest, labs)
    : refused('Only the owner of this lab can do that')
}

/**
 * Dispatches what is done to the lab `id` by someone who may do it.
 * @param path what comes after the lab
 */
async function changeLab(
  { method, body, userId }: LabRequest,
  id: string,
  path: (string | undefined)[],
  labs: Labs,
): Promise<ApiResponse> {
  const [part = '', which, ...rest] = path
  if (rest.length > 0 || (which !== undefined && part !== 'staff')) return NO_ENDPOINT

  switch (part) {
    case '': {
      if (method === 'DELETE') {
        await labs.remove(id)
        return { status: 204 }
      }
      if (method !== 'PATCH') return methodNotAllowed(method)

      const [name, starter] = [nameIn(body), starterIn(body)]
      const isNamed = (body as { name?: unknown } | null)?.name !== undefined
      if (starter === 'malformed') return badRequest(NEEDS_STARTER)
      if (name === undefined && (isNamed || starter === undefined)) return badRequest(NEEDS_NAME)
      if (starter !== undefined && !(await labs.setStarter(id, starter.id))) return NO_STARTER
      if (name !== undefined) await labs.rename(id, name)
      break
    }

    case 'link':
      if (method === 'PUT') await labs.renewLink(id)
      else if (method === 'DELETE') await labs.endLink(id)
      else return methodNotAllowed(method)
      break

    case 'staff': {
      if (which !== undefined) {
        if (method !== 'DELETE') return methodNotAllowed(method)
        await (which === userId ? labs.leave(userId, id) : labs.removeStaff(id, which))
        return { status: 204 }
      }
      if (method !== 'PUT') return methodNotAllowed(method)
      const email = field(body, 'email')
      if (email === undefined) return badRequest('adding someone needs a string `email` field')
      const staff = await labs.addStaff(id, email)
      return staff === undefined
        ? { status: 404, body: { error: 'No other instructor has that address' } }
        : { status: 200, body: { staff } }
    }

    default:
      return NO_ENDPOINT
  }
  // It can be gone by now.
  const lab = await labs.find(userId, id)
  return lab === undefined ? noLab(id) : { status: 200, body: lab }
}

const NEEDS_STARTER = '`starter` has to be the id of a project, or null'

/** @returns what `body` has to say about the project that students start with, if anything */
function starterIn(body: unknown): { id: string | null } | 'malformed' | undefined {
  const { starter } = (body ?? {}) as { starter?: unknown }
  if (starter === undefined) return undefined
  return starter === null || typeof starter === 'string' ? { id: starter } : 'malformed'
}

const NO_STARTER: ApiResponse = {
  status: 409,
  body: { error: 'A lab starts with a project of its owner\'s, other than Scratch' },
}

const NO_ENDPOINT: ApiResponse = { status: 404, body: { error: 'No such endpoint' } }

function noLab(id: string): ApiResponse {
  return { status: 404, body: { error: `No such lab: ${id}` } }
}

function refused(error: string): ApiResponse {
  return { status: 403, body: { error } }
}
