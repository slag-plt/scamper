import { version } from '../package.json'
import type { Access } from '../../src/live/sharing'
import { isDocumentName } from '../../src/live/text'
import type { FileName } from './documents'
import { toSharedFile } from './shares'
import type { FoundFile, HistoryStore, Stores } from './stores'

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

/** Where the file-system routes live, mirroring the `FS` interface. */
const FS_ROOT = `${API_ROOT}/fs`

/** Where the save-history routes live, mirroring the `History` interface. */
const HISTORY_ROOT = `${API_ROOT}/history`

/** Where a file's owner sees and changes who may open it (#903). */
const SHARING_ROOT = `${API_ROOT}/sharing`

/** Where the files of others are, for those they are shared with. */
const SHARED_ROOT = `${API_ROOT}/shared`

/** A reply, with the status to send it under. A body of undefined sends none. */
export interface ApiResponse {
  status: number
  body?: unknown
  /**
   * Raw bytes to send as `application/octet-stream` instead of a JSON body.
   *
   * How a file's contents travel (#385). A user's files are not all text, and
   * wrapping bytes in JSON would mean base64 -- a third more traffic, four
   * copies of a multi-megabyte payload per request, and an encoding no layer
   * could tell from the filename without guessing.
   */
  bytes?: Uint8Array
}

/** A parsed request, independent of how it arrived over HTTP. */
export interface ApiRequest {
  method: string
  /** The request's pathname, still percent-encoded. */
  path: string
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
   * The server's clock, passed in rather than read here so routing stays a
   * pure function of its inputs and a test can pin the time.
   */
  now: Date
  /**
   * Whose files these are, or null if the request carried no session.
   *
   * Resolved by the HTTP layer and checked here rather than there, so the rule
   * that every route but `health` needs a session is stated where the routes
   * are -- and where a test can pin it.
   */
  userId: string | null
}

export type { Stores }

/** @returns the string at `key` in `body`, or undefined if it is not one */
function field(body: unknown, key: string): string | undefined {
  if (typeof body !== 'object' || body === null) return undefined

  const value = (body as Record<string, unknown>)[key]
  return typeof value === 'string' ? value : undefined
}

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
  const { method, path, body, now, userId } = request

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
  if (path === `${API_ROOT}/health`) {
    return ((await stores.reachable?.()) ?? true)
      ? { status: 200, body: { status: 'ok', api: API_ROOT, version } }
      : { status: 503, body: { status: 'degraded', api: API_ROOT, version } }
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

  if (path.startsWith(`${HISTORY_ROOT}/`)) {
    return routeHistory(method, path, body, now, userId, stores.history)
  }

  if (path === `${FS_ROOT}/files`) {
    if (method !== 'GET') return methodNotAllowed(method)
    return { status: 200, body: { files: await stores.files.list(userId) } }
  }

  if (path === `${FS_ROOT}/rename`) {
    if (method !== 'POST') return methodNotAllowed(method)

    const from = field(body, 'from')
    const to = field(body, 'to')
    if (from === undefined || to === undefined) {
      return badRequest('rename needs string `from` and `to` fields')
    }

    return (await stores.documents.rename({ owner: userId, name: from }, to))
      ? { status: 204 }
      : notFound(from)
  }

  if (path.startsWith(`${FS_ROOT}/files/`)) {
    // A filename is one percent-encoded path segment, so it round-trips names
    // holding slashes, spaces, or anything else a student types.
    const name = decodeURIComponent(path.slice(`${FS_ROOT}/files/`.length))
    return routeFile(request, { owner: userId, name }, stores)
  }

  if (path === `${API_ROOT}/documents`) {
    if (method !== 'POST') return methodNotAllowed(method)

    // One's own by its name, and someone else's by its id.
    const name = field(body, 'name')
    const id = field(body, 'file')
    if ((name === undefined) === (id === undefined)) {
      return badRequest('opening needs a string `name` or `file` field, and not both')
    }

    const shared = id === undefined ? undefined : await stores.shares.find(userId, id)
    const file = name === undefined ? shared : { owner: userId, name }
    const opened = file && (await stores.documents.open(file))
    if (opened === undefined) return notFound(name ?? id ?? '')
    if (typeof opened === 'string') return { status: 409, body: { reason: opened } }
    return { status: 200, body: { ...opened, ...(shared && { file: toSharedFile(shared) }) } }
  }

  // Shared files are only ever edited live, so without that there are none.
  if (stores.documents.isLive) {
    if (path.startsWith(`${SHARING_ROOT}/`)) return routeSharing(request, userId, stores)
    if (path === SHARED_ROOT || path.startsWith(`${SHARED_ROOT}/`)) {
      return routeShared(request, userId, stores)
    }
  }

  return { status: 404, body: { error: `No such endpoint: ${path}` } }
}

/** Dispatches the read/write/delete routes for a single named file. */
async function routeFile(
  request: ApiRequest,
  file: FileName,
  stores: Stores,
): Promise<ApiResponse> {
  const { method, body, ifMatch, now } = request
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
        await keepVersion(file, bytes, now, stores.history)
        return { status: 401, body: { error: 'This page is too old to save with' } }
      }

      const saved = await documents.write(file, bytes, ifMatch?.replaceAll('"', ''))
      return saved
        ? { status: 204 }
        : { status: 412, body: { error: `${name} has changed` } }
    }

    case 'DELETE':
      return (await documents.remove(file, now))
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
 * Where files are edited live, that would undo what everyone else types. The answer
 * for it is 401: these pages then offer to sign in again, and both doing so and
 * declining reload the page, into a version that knows better.
 */
async function isFromOldPage(
  { client, ifMatch }: ApiRequest,
  file: FileName,
  { documents }: Stores,
): Promise<boolean> {
  return (
    documents.isLive &&
    client === undefined &&
    ifMatch === undefined &&
    isDocumentName(file.name) &&
    (await documents.read(file)) !== undefined
  )
}

/** Adds what was not saved to the history of `file`, once, unless it is not text. */
async function keepVersion(
  { owner, name }: FileName,
  bytes: Uint8Array,
  now: Date,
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
  if (await history.has(owner, name, contents)) return
  await history.record(owner, name, contents, now, true)
}

/**
 * Dispatches what a file's owner does to share it. Each of these answers who has the
 * file then: `sharing/{name}`, `sharing/{name}/links/{access}`, and
 * `sharing/{name}/members/{id}`.
 */
async function routeSharing(
  { method, path }: ApiRequest,
  userId: string,
  { shares }: Stores,
): Promise<ApiResponse> {
  const [name, what, which, ...more] = partsOf(path, SHARING_ROOT)
  const file = { owner: userId, name }

  if (what === undefined) {
    if (method === 'DELETE') await shares.remove(file)
    else if (method !== 'GET') return methodNotAllowed(method)
  } else if (what === 'links' && isAccess(which) && more.length === 0) {
    if (method === 'PUT') await shares.addLink(file, which)
    else if (method === 'DELETE') await shares.removeLink(file, which)
    else return methodNotAllowed(method)
  } else if (what === 'members' && which !== undefined && more.length === 0) {
    if (method !== 'DELETE') return methodNotAllowed(method)
    await shares.remove(file, which)
  } else {
    return { status: 404, body: { error: `No such endpoint: ${path}` } }
  }

  const sharing = await shares.sharingOf(file)
  return sharing === undefined ? notFound(name) : { status: 200, body: sharing }
}

/** @returns what comes below `root` in `path`, which has at least one part there */
function partsOf(path: string, root: string): [string, ...(string | undefined)[]] {
  const [first, ...rest] = path.slice(`${root}/`.length).split('/').map(decodeURIComponent)
  return [first, ...rest]
}

function isAccess(value: string | undefined): value is Access {
  return value === 'edit' || value === 'view'
}

/**
 * Dispatches what those do that a file is shared with: `shared` lists such files and
 * follows links, `shared/{id}` is the file itself, and `shared/{id}/history` and
 * `shared/{id}/history/{version}` its history, as for one's own.
 */
async function routeShared(
  { method, path, body }: ApiRequest,
  userId: string,
  stores: Stores,
): Promise<ApiResponse> {
  const { shares } = stores
  if (path === SHARED_ROOT) {
    if (method === 'GET') return { status: 200, body: { files: await shares.sharedWith(userId) } }
    if (method !== 'POST') return methodNotAllowed(method)

    const link = field(body, 'link')
    if (link === undefined) return badRequest('following needs a string `link` field')

    const file = await shares.follow(userId, link)
    return file === undefined ? notFound('that link leads nowhere') : { status: 200, body: file }
  }

  const [id, what, ...rest] = partsOf(path, SHARED_ROOT)
  if (what === undefined && method === 'DELETE') {
    return (await shares.leave(userId, id)) ? { status: 204 } : notFound(id)
  }

  const file = await shares.find(userId, id)
  if (file === undefined) return notFound(id)
  // Only for those who may edit it: what someone deleted before sharing the file is in
  // its history too.
  const isThere =
    what === undefined || (what === 'history' && file.access === 'edit' && rest.length < 2)
  if (!isThere) return { status: 404, body: { error: `No such endpoint: ${path}` } }
  if (method !== 'GET') return methodNotAllowed(method)

  const answer =
    what === undefined
      ? await readShared(file, stores)
      : await readSharedHistory(file, rest[0], stores)
  // It was read by its name, which can be another file's by now.
  const isSame = (await shares.find(userId, id))?.name === file.name
  return isSame ? answer : notFound(id)
}

async function readShared(file: FoundFile, { documents }: Stores): Promise<ApiResponse> {
  const bytes = await documents.read(file)
  return bytes === undefined ? notFound(file.id) : { status: 200, bytes }
}

/** @param version the id of one, for its contents, or undefined to list them all */
async function readSharedHistory(
  { owner, name }: FoundFile,
  version: string | undefined,
  { history }: Stores,
): Promise<ApiResponse> {
  if (version === undefined) return { status: 200, body: await history.index(owner, name) }

  const contents = await history.read(owner, name, version)
  return contents === null ? notFound(version) : { status: 200, body: { contents } }
}

/**
 * Dispatches the save-history routes.
 *
 * These deliberately do not mirror the file routes one for one: `files` and
 * `files/{name}` answer with times and deletion marks only, and contents come
 * from `files/{name}/{id}` one version at a time. A history holds up to fifty
 * copies of a file, so shipping them all to draw a list of timestamps would
 * undo the reason for keeping snapshots as rows.
 */
async function routeHistory(
  method: string,
  path: string,
  body: unknown,
  now: Date,
  userId: string,
  history: HistoryStore,
): Promise<ApiResponse> {
  if (path === `${HISTORY_ROOT}/rename`) {
    if (method !== 'POST') return methodNotAllowed(method)

    const from = field(body, 'from')
    const to = field(body, 'to')
    if (from === undefined || to === undefined) {
      return badRequest('rename needs string `from` and `to` fields')
    }

    // Renaming the file has moved its history already. What is under the old name
    // by now is another file's.
    return { status: 204 }
  }

  if (path === `${HISTORY_ROOT}/files`) {
    if (method !== 'GET') return methodNotAllowed(method)
    return { status: 200, body: { files: await history.list(userId) } }
  }

  if (!path.startsWith(`${HISTORY_ROOT}/files/`)) {
    return { status: 404, body: { error: `No such endpoint: ${path}` } }
  }

  const rest = path.slice(`${HISTORY_ROOT}/files/`.length).split('/')
  const name = decodeURIComponent(rest[0])

  // `files/{name}/{id}` -- one version's contents.
  if (rest.length === 2) {
    if (method !== 'GET') return methodNotAllowed(method)

    const contents = await history.read(
      userId,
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
      return { status: 200, body: await history.index(userId, name) }

    case 'POST': {
      const contents = field(body, 'contents')
      if (contents === undefined) {
        return badRequest('recording needs a string `contents` field')
      }

      const force = (body as { force?: unknown }).force === true
      return {
        status: 200,
        body: await history.record(userId, name, contents, now, force),
      }
    }

    case 'DELETE':
      // Deleting the file has marked it already, as for a rename.
      return { status: 204 }

    default:
      return methodNotAllowed(method)
  }
}

/** @returns the 404 reply for a file the store does not hold */
function notFound(name: string): ApiResponse {
  return { status: 404, body: { error: `No such file: ${name}` } }
}

/** @returns the 400 reply for a request whose body is missing a field */
function badRequest(message: string): ApiResponse {
  return { status: 400, body: { error: message } }
}

/** @returns the 405 reply for a known path under an unsupported method */
function methodNotAllowed(method: string): ApiResponse {
  return { status: 405, body: { error: `Method not allowed: ${method}` } }
}
