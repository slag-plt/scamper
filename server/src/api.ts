import { version } from '../package.json'
import type { Access, ProjectFiles, Role } from '../../src/fs/projects'
import { isDocumentName } from '../../src/live/text'
import { routeAdmin } from './admin-routes'
import type { FileName } from './documents'
import { routeLabs } from './lab-routes'
import {
  badRequest,
  field,
  methodNotAllowed,
  nameIn,
  NEEDS_NAME,
  type ApiResponse,
} from './replies'
import {
  ProjectGone,
  type HistoryStore,
  type Projects,
  type Refused,
  type Stores,
  type Transfer,
  type Transfers,
} from './stores'

/**
 * The prefix every route lives under.
 *
 * Scamper's front end deploys to a versioned directory per release (see
 * `scripts/deploy`) and old releases stay reachable at their URLs indefinitely,
 * so one server always serves many client versions at once. Namespacing from
 * the first commit means a breaking change can ship as `/api/v2` alongside
 * `/api/v1` instead of stranding clients that will never be rebuilt.
 */
export const API_ROOT = '/api/v1'

/** Where the projects are, and below the id of each what is in it. */
const PROJECTS_ROOT = `${API_ROOT}/projects`

/** The same for labs. See `lab-routes.ts`. */
const LABS_ROOT = `${API_ROOT}/labs`

/** What only administrators do. See `admin-routes.ts`. */
const ADMIN_ROOT = `${API_ROOT}/admin`

// What each project has, below its own address. Below `API_ROOT` itself, these are of
// the Scratch project of whoever asks, for pages from before projects and for scripts.

/** Where the file-system routes live, mirroring the `FS` interface. */
const FS_ROOT = '/fs'

/** Where the save-history routes live, mirroring the `History` interface. */
const HISTORY_ROOT = '/history'

/** A parsed request, independent of how it arrived over HTTP. */
export interface ApiRequest {
  method: string
  /** The request's pathname, still percent-encoded. */
  path: string
  /** What comes after the question mark, if there is one. */
  query?: URLSearchParams
  /**
   * The request body: a `Uint8Array` when it arrived as
   * `application/octet-stream`, the parsed JSON otherwise, and undefined if the
   * request carried no body at all.
   */
  body?: unknown
  /**
   * The `If-Match` header: the quoted fingerprint of the text that a save may
   * replace (#884). A client from before that sends none, and replaces anything.
   */
  ifMatch?: string
  /**
   * The `Scamper-Client` header: the version of Scamper that is asking, or
   * undefined for 4.11.0 and older, and for a script that does not say (#902).
   * Only whether it is there tells: what is on main before the next release
   * also calls itself 4.11.0.
   */
  client?: string
  /**
   * Whether it comes from a page of this site, by its `Origin` header. Anything else that
   * the browser has open can only be another page on a host beside this one, for which it
   * sends the cookie along too.
   */
  isFromSite?: boolean
  /**
   * The server's clock, passed in rather than read here so routing stays a
   * pure function of its inputs and a test can pin the time.
   */
  now: Date
  /**
   * Who is asking, or null if the request carried no session.
   *
   * Resolved by the HTTP layer and checked here rather than there, so the rule
   * that every route but `health` needs a session is stated where the routes
   * are -- and where a test can pin it.
   */
  userId: string | null
}

/** A request with a session. */
type SignedInRequest = ApiRequest & { userId: string }

export type { ApiResponse, Stores }

/**
 * Dispatches one request against `store`.
 *
 * Kept free of `node:http` so it can be exercised directly: every route is a
 * plain function from a request to a reply.
 *
 * @returns the reply to send, including the 404 for an unclaimed path and the
 *          405 for a path that exists under a method it does not serve
 */
export async function route(
  request: ApiRequest,
  stores: Stores,
): Promise<ApiResponse> {
  const { method, path, body, userId } = request

  // Answered without a session: it says the server is up and which API this
  // is, and a client asks it before anyone has logged in.
  //
  // It reports the *storage* too, not merely this process. A server whose
  // database is unreachable answers every request as though nobody were signed
  // in -- reading a session is itself a query, and a query that fails yields no
  // user -- so a bare "ok" here would leave the IDE telling a student their
  // session had ended and offering a sign-in that could not work either.
  // Reporting degraded puts it into the offline state it already handles
  // properly (src/app/web/connectivity.ts).
  //
  // Pages that are open ask this again and again, so it also has the notice for everyone
  // (#920). If that cannot be read, the server is no less alive.
  if (path === `${API_ROOT}/health`) {
    if (!((await stores.reachable?.()) ?? true)) {
      return { status: 503, body: { status: 'degraded', api: API_ROOT, version } }
    }
    const notice = await stores.notices.current().catch((error: unknown) => {
      console.error('Could not read the notice for everyone:', error)
      return undefined
    })
    return { status: 200, body: { status: 'ok', api: API_ROOT, version, notice } }
  }

  if (userId === null) {
    // The same confusion, from the other side: with the storage out of reach
    // there is no telling "not signed in" from "could not check", and only one
    // of those is the student's to act on. Asked only when there is no session,
    // so a signed-in request never pays for it.
    if (!((await stores.reachable?.()) ?? true)) {
      return {
        status: 503,
        body: { error: 'Storage is unavailable' },
      }
    }
    return {
      status: 401,
      body: { error: 'Not signed in' },
    }
  }

  try {
    if (path === PROJECTS_ROOT || path.startsWith(`${PROJECTS_ROOT}/`)) {
      return await routeProjects(request, userId, stores)
    }
    if (path === LABS_ROOT || path.startsWith(`${LABS_ROOT}/`)) {
      return await routeLabs(
        { method, path: path.slice(LABS_ROOT.length), body, userId }, stores.labs)
    }
    if (path === ADMIN_ROOT || path.startsWith(`${ADMIN_ROOT}/`)) {
      return await routeAdmin(
        { ...request, userId, path: path.slice(ADMIN_ROOT.length) }, stores)
    }
    const scratch = await stores.projects.scratchOf(userId)
    return await routeFiles(
      { ...request, userId, path: path.slice(API_ROOT.length) }, scratch, 'owner', stores)
  } catch (error) {
    // As for an address that ends in a lone `%`.
    if (error instanceof URIError) return badRequest('That is no address')
    if (!(error instanceof ProjectGone)) throw error
    return { status: 404, body: { error: 'The project was deleted meanwhile' } }
  }
}

/** Dispatches what is done with projects, and with what is in them. */
async function routeProjects(
  request: ApiRequest,
  userId: string,
  stores: Stores,
): Promise<ApiResponse> {
  const { method, path, body } = request
  const { projects, shares, labs, documents } = stores

  if (path === PROJECTS_ROOT) {
    // Which also makes it, so that it is in the list.
    const scratch = await projects.scratchOf(userId)
    if (method === 'GET') {
      return { status: 200, body: { projects: await labs.addTo(await projects.list(userId)) } }
    }
    if (method !== 'POST') return methodNotAllowed(method)

    const name = nameIn(body)
    if (name === undefined) return badRequest(NEEDS_NAME)
    const files = filesIn(body)
    if (files === 'malformed') return badRequest(NEEDS_FILES)
    if (files?.move !== undefined && files.project !== scratch) {
      return { status: 403, body: { error: 'Only files of your Scratch project can move' } }
    }

    const transfers = files && (await transfersOf(files, userId, projects))
    if (transfers !== undefined && 'status' in transfers) return transfers
    const made = await documents.createProject({ ownerId: userId, name }, transfers)
    return 'id' in made ? { status: 200, body: made } : refusal(made)
  }

  if (path === `${PROJECTS_ROOT}/link` || path === `${PROJECTS_ROOT}/join`) {
    if (method !== 'POST') return methodNotAllowed(method)
    const link = field(body, 'link')
    if (link === undefined) return badRequest('following a link needs a string `link` field')
    const answer = path === `${PROJECTS_ROOT}/link`
      ? await shares.invitation(userId, link)
      : await shares.follow(userId, link)
    return answer === undefined
      ? { status: 404, body: { error: 'That link leads nowhere' } }
      : { status: 200, body: answer }
  }

  const [encoded, ...rest] = path.slice(PROJECTS_ROOT.length + 1).split('/')
  const id = decodeURIComponent(encoded)
  const role = await projects.roleOf(userId, id)
  if (role === undefined) return noProject(id)

  if (rest[0] === 'sharing') {
    return role === 'owner'
      ? routeSharing(method, rest.slice(1), id, stores)
      : notAllowed(role)
  }

  switch (rest.join('/')) {
    case '': {
      if (method === 'GET') {
        const found = await projects.find(userId, id)
        if (found === undefined) return noProject(id)
        return { status: 200, body: (await labs.addTo([found]))[0] }
      }
      if (method !== 'PATCH' && method !== 'DELETE') return methodNotAllowed(method)
      if (role !== 'owner') return notAllowed(role)
      if (method === 'DELETE') {
        if (await shares.removeProject(id)) return { status: 204 }
        const { members } = await shares.sharingOf(id)
        return members.length > 0
          ? { status: 409, body: { error: 'Others have this project' } }
          : changed(false)
      }
      const name = nameIn(body)
      return name === undefined
        ? badRequest(NEEDS_NAME)
        : changed(await projects.rename(id, name))
    }

    case 'archived': {
      if (method !== 'PUT' && method !== 'DELETE') return methodNotAllowed(method)
      const isDone = await projects.setArchived(userId, id, method === 'PUT')
      return isDone || role !== 'instructor'
        ? changed(isDone)
        : { status: 403, body: { error: 'This project is not in your list' } }
    }

    case 'membership':
      if (method !== 'DELETE') return methodNotAllowed(method)
      return (await shares.leave(userId, id)) ? { status: 204 } : notAllowed(role)

    case 'lab':
      if (method !== 'DELETE') return methodNotAllowed(method)
      if (role !== 'owner') return notAllowed(role)
      return (await labs.takeOut(id))
        ? { status: 204 }
        : { status: 409, body: { error: 'The lab\'s link still works' } }

    case 'files': {
      if (method !== 'POST') return methodNotAllowed(method)
      if (role === 'view') return notAllowed(role)
      const files = filesIn(body)
      if (files === undefined || files === 'malformed' || files.move !== undefined) {
        return badRequest(NEEDS_FILES)
      }
      const transfers = await transfersOf(files, userId, projects)
      if ('status' in transfers) return transfers
      const refused = await documents.addFiles(id, transfers, userId)
      return refused === undefined ? { status: 204 } : refusal(refused)
    }

    default:
      return routeFiles(
        { ...request, userId, path: `/${rest.join('/')}` }, id, role, stores)
  }
}

/**
 * Dispatches what an owner does about whom the project `id` is shared with. Each change
 * answers how that is then.
 * @param path what comes after `sharing`
 */
async function routeSharing(
  method: string,
  path: (string | undefined)[],
  id: string,
  { shares }: Stores,
): Promise<ApiResponse> {
  const [kind, encoded, ...rest] = path
  const which = encoded === undefined ? undefined : decodeURIComponent(encoded)

  if (kind === undefined) {
    if (method === 'DELETE') await shares.remove(id)
    else if (method !== 'GET') return methodNotAllowed(method)
  } else if (rest.length === 0 && kind === 'links' && isAccess(which)) {
    if (method === 'DELETE') await shares.removeLink(id, which)
    else if (method !== 'PUT') return methodNotAllowed(method)
    else if (!(await shares.addLink(id, which))) return changed(false)
  } else if (rest.length === 0 && kind === 'members' && which !== undefined) {
    if (method !== 'DELETE') return methodNotAllowed(method)
    await shares.remove(id, which)
  } else {
    return { status: 404, body: { error: 'No such endpoint' } }
  }
  return { status: 200, body: await shares.sharingOf(id) }
}

function isAccess(text: string | undefined): text is Access {
  return text === 'edit' || text === 'view'
}

const NEEDS_FILES = '`from` needs a `project`, a `folder`, and `names`'

/** @returns the files that `body` asks for in `from`, or undefined if it asks for none */
function filesIn(body: unknown): ProjectFiles | 'malformed' | undefined {
  const { from } = (body ?? {}) as { from?: unknown }
  if (from === undefined) return undefined

  const [project, folder] = [field(from, 'project'), field(from, 'folder')]
  const { names, move } = (from ?? {}) as { names?: unknown; move?: unknown }
  const isGood =
    project !== undefined && folder !== undefined &&
    Array.isArray(names) && names.every((name) => typeof name === 'string') &&
    (move === undefined || typeof move === 'string')
  return isGood ? { project, folder, names, move } : 'malformed'
}

/** @returns what `files` asks for, or the reply if its project is not there for `userId` */
async function transfersOf(
  { project, folder, names, move }: ProjectFiles,
  userId: string,
  projects: Projects,
): Promise<Transfers | ApiResponse> {
  if ((await projects.roleOf(userId, project)) === undefined) return noProject(project)

  const prefix = folder === '' ? '' : `${folder}/`
  const transfer = (name: string, isMoved: boolean): Transfer => ({
    name,
    as: name.startsWith(prefix) ? name.slice(prefix.length) : name,
    isMoved,
  })
  const files = names.map((name) => transfer(name, false))
  // Last, so that what is typed into it meanwhile has the best chance to come along.
  if (move !== undefined) files.push(transfer(move, true))
  return { from: project, files }
}

/** @returns the reply to a request for files that cannot be had */
function refusal(refused: Refused): ApiResponse {
  return 'missing' in refused
    ? notFound(refused.missing)
    : { status: 409, body: { taken: refused.taken } }
}

/** @returns the reply to a change of a project, which a Scratch project does not take */
function changed(isChanged: boolean): ApiResponse {
  return isChanged
    ? { status: 204 }
    : { status: 403, body: { error: 'That cannot be done to a Scratch project' } }
}

/** @returns the reply to what someone may not do with a project, though they have it */
function notAllowed(role: Role): ApiResponse {
  const error = role === 'view'
    ? 'You can only look at this project'
    : 'Only the owner of this project can do that'
  return { status: 403, body: { error } }
}

/**
 * Dispatches what is done with the files of one project.
 * @param request with a `path` that starts at the project
 * @param role that whoever asks has in it
 */
async function routeFiles(
  request: SignedInRequest,
  projectId: string,
  role: Role,
  stores: Stores,
): Promise<ApiResponse> {
  const { method, path, body } = request

  // Which leaves out the history: earlier versions are for those who edit.
  const isToView =
    (method === 'GET' && path.startsWith(`${FS_ROOT}/`)) || path === '/documents'
  if (role === 'view' && !isToView) return notAllowed(role)

  if (path.startsWith(`${HISTORY_ROOT}/`)) {
    return routeHistory(request, projectId, stores)
  }

  if (path === `${FS_ROOT}/files`) {
    if (method !== 'GET') return methodNotAllowed(method)
    return { status: 200, body: { files: await stores.files.list(projectId) } }
  }

  if (path === `${FS_ROOT}/rename`) {
    if (method !== 'POST') return methodNotAllowed(method)

    const from = field(body, 'from')
    const to = field(body, 'to')
    if (from === undefined || to === undefined) {
      return badRequest('rename needs string `from` and `to` fields')
    }

    return (await stores.documents.rename({ projectId, name: from }, to, request.userId))
      ? { status: 204 }
      : notFound(from)
  }

  if (path.startsWith(`${FS_ROOT}/files/`)) {
    // A filename is one percent-encoded path segment, so it round-trips names
    // holding slashes, spaces, or anything else a student types.
    const name = decodeURIComponent(path.slice(`${FS_ROOT}/files/`.length))
    return routeFile(request, { projectId, name }, stores)
  }

  if (path === '/documents') {
    if (method !== 'POST') return methodNotAllowed(method)

    const name = field(body, 'name')
    if (name === undefined) return badRequest('opening needs a string `name` field')

    const opened = await stores.documents.open({ projectId, name })
    if (opened === undefined) return notFound(name)
    return typeof opened === 'string'
      ? { status: 409, body: { reason: opened } }
      : { status: 200, body: opened }
  }

  return { status: 404, body: { error: `No such endpoint: ${path}` } }
}

/** Dispatches the read/write/delete routes for a single named file. */
async function routeFile(
  request: SignedInRequest,
  file: FileName,
  stores: Stores,
): Promise<ApiResponse> {
  const { method, body, ifMatch, now, userId } = request
  const { documents } = stores
  const { name } = file

  switch (method) {
    case 'GET': {
      const contents = await documents.read(file)
      return contents === undefined
        ? notFound(name)
        : { status: 200, bytes: contents }
    }

    case 'PUT': {
      // A file is bytes, so its contents are the body itself rather than a
      // field in an envelope. An empty body is an empty file -- a real thing a
      // student can save -- so it is only the *shape* that is rejected here.
      //
      // `ArrayBuffer.isView` rather than `instanceof Uint8Array`: the latter
      // compares prototypes, so it answers false for a view made in another
      // realm -- which is exactly what a jsdom `TextEncoder` hands back. The
      // brand check holds wherever the bytes were made.
      if (!ArrayBuffer.isView(body)) {
        return badRequest('save needs an application/octet-stream body')
      }

      const bytes = new Uint8Array(body.buffer, body.byteOffset, body.byteLength)
      if (await isFromOldPage(request, file, stores)) {
        await keepVersion(file, bytes, request, stores.history)
        return { status: 401, body: { error: 'This page is too old to save with. Reload it.' } }
      }

      const expected = ifMatch?.replaceAll('"', '')
      const saved = await documents.write(file, bytes, expected, userId)
      return saved
        ? { status: 204 }
        : { status: 412, body: { error: `${name} has changed` } }
    }

    case 'DELETE':
      return (await documents.remove(file, now, userId))
        ? { status: 204 }
        : notFound(name)

    default:
      return methodNotAllowed(method)
  }
}

/**
 * @returns whether this saves over a file as Scamper 4.11.0 does and older ones,
 *          without saying over what. Such a page saves its text every 3 seconds,
 *          also when it was left open since last week.
 *
 * That would undo what everyone else types. The answer for it is 401, since these pages
 * show no message of the server's: they then offer to sign in again, and both doing so
 * and declining reload the page, into a version that knows better.
 */
async function isFromOldPage(
  { client, ifMatch }: ApiRequest,
  file: FileName,
  { documents }: Stores,
): Promise<boolean> {
  return (
    client === undefined &&
    ifMatch === undefined &&
    isDocumentName(file.name) &&
    (await documents.read(file)) !== undefined
  )
}

/** Adds what was not saved to the history of `file`, once, unless it is not text. */
async function keepVersion(
  { projectId, name }: FileName,
  bytes: Uint8Array,
  { now, userId }: SignedInRequest,
  history: HistoryStore,
): Promise<void> {
  let contents: string
  try {
    contents = new TextDecoder('utf-8', { fatal: true }).decode(bytes)
  } catch {
    return
  }
  // Any version, not only the newest: this text comes again and again, and would
  // push all the others out.
  if (await history.has(projectId, name, contents)) return
  await history.record(projectId, name, contents, now, true, [userId])
}

/**
 * Dispatches the save-history routes.
 *
 * These deliberately do not mirror the file routes one for one: `files` and
 * `files/{name}` answer with times and deletion marks only, and contents come
 * from `files/{name}/{id}` one version at a time. A history holds up to 200
 * copies of a file, so shipping them all to draw a list of timestamps would
 * undo the reason for keeping snapshots as rows.
 */
async function routeHistory(
  { method, path, body, now, userId }: SignedInRequest,
  projectId: string,
  { history, documents }: Stores,
): Promise<ApiResponse> {
  if (path === `${HISTORY_ROOT}/files`) {
    if (method !== 'GET') return methodNotAllowed(method)
    return { status: 200, body: { files: await history.list(projectId) } }
  }

  if (!path.startsWith(`${HISTORY_ROOT}/files/`)) {
    return { status: 404, body: { error: `No such endpoint: ${path}` } }
  }

  const rest = path.slice(`${HISTORY_ROOT}/files/`.length).split('/')
  const name = decodeURIComponent(rest[0])

  // `files/{name}/has` -- whether any version has exactly these contents. The ids below
  // are numbers, so none is called that.
  if (rest.length === 2 && rest[1] === 'has') {
    if (method !== 'POST') return methodNotAllowed(method)

    const contents = field(body, 'contents')
    if (contents === undefined) {
      return badRequest('looking for a version needs a string `contents` field')
    }
    return { status: 200, body: { has: await history.has(projectId, name, contents) } }
  }

  // `files/{name}/{id}` -- one version's contents.
  if (rest.length === 2) {
    if (method !== 'GET') return methodNotAllowed(method)

    const contents = await history.read(
      projectId,
      name,
      decodeURIComponent(rest[1]),
    )
    return contents === null
      ? { status: 404, body: { error: `No such snapshot: ${rest[1]}` } }
      : { status: 200, body: { contents } }
  }

  if (rest.length !== 1) {
    return { status: 404, body: { error: `No such endpoint: ${path}` } }
  }

  switch (method) {
    case 'GET':
      return { status: 200, body: await history.index(projectId, name) }

    case 'POST': {
      const contents = field(body, 'contents')
      if (contents === undefined) {
        return badRequest('recording needs a string `contents` field')
      }

      const force = (body as { force?: unknown }).force === true
      return {
        status: 200,
        body: await documents.record({ projectId, name }, contents, now, force, userId),
      }
    }

    default:
      return methodNotAllowed(method)
  }
}

/** @returns the 404 reply for a file the store does not hold */
function notFound(name: string): ApiResponse {
  return { status: 404, body: { error: `No such file: ${name}` } }
}

/** @returns the 404 reply for a project that is not there, or not for whoever asks */
function noProject(id: string): ApiResponse {
  return { status: 404, body: { error: `No such project: ${id}` } }
}
