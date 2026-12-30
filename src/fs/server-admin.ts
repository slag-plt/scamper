import type {
  AccountDetail,
  AccountEntry,
  AccountProject,
  Deletion,
  LogPart,
  LogQuery,
  Overview,
  Person,
} from './admin'
import { accepted, ask } from './ask-server'
import type { FS } from './fs'
import ServerFileSystem from './server'
import { ANSWER_TIMEOUT_MS } from './unreachable'

/** How long a change may take, such as a new password while the server has much to do. */
const CHANGE_TIMEOUT_MS = 30_000

/** Raised for what the server does not do, such as adding someone who has an account. */
export class RefusedError extends Error {}

/** What administrators do on the server (#920). See `admin-routes.ts` there. */
export class ServerAdmin {
  /** @param serverUrl the address of the server's API, e.g. `/api/v1` */
  constructor(private readonly serverUrl: string) {}

  /** @returns how the server is doing, or undefined for someone who is no administrator */
  overview(): Promise<Overview | undefined> {
    return this.look('/admin/overview')
  }

  /** @returns every account, or undefined for the same reason */
  async accounts(): Promise<AccountEntry[] | undefined> {
    return (await this.look<{ accounts: AccountEntry[] }>('/admin/accounts'))?.accounts
  }

  /** @returns an account, null if there is none, or undefined for the same reason */
  async account(id: string): Promise<AccountDetail | null | undefined> {
    const response = await this.ask('GET', pathOf(id), undefined, ANSWER_TIMEOUT_MS)
    if (response.status === 403) return undefined
    return response.status === 404 ? null : json(response)
  }

  /** @returns why there can be no account for each of `people`, or null where there can */
  async problemsWith(people: Person[]): Promise<(string | null)[]> {
    const response = await this.ask('POST', '/check', { people })
    return (await json<{ problems: (string | null)[] }>(response)).problems
  }

  /**
   * Adds someone.
   * @param isAgain whether an earlier try had no answer, and may have added them already.
   *        Then they get another password, since nobody has seen the first one.
   * @returns their password
   */
  async add(person: Person, isAgain: boolean): Promise<string> {
    const response = await this.ask('POST', '', person)
    if (response.status === 409 && isAgain) {
      return this.resetPassword(((await response.json()) as { existingId: string }).existingId)
    }
    return (await json<{ password: string }>(response)).password
  }

  async rename(id: string, name: string): Promise<void> {
    await done(await this.ask('PATCH', pathOf(id), { name }))
  }

  /** Changes the address that someone signs in with. */
  async changeAddress(id: string, email: string): Promise<void> {
    await done(await this.ask('PUT', `${pathOf(id)}/email`, { email }))
  }

  /** @returns the new password, which ends the sessions that there were */
  async resetPassword(id: string): Promise<string> {
    const response = await this.ask('POST', `${pathOf(id)}/password`)
    return (await json<{ password: string }>(response)).password
  }

  /** Says whether someone may run labs, and signs them out if not, unless they administer too. */
  async setInstructor(id: string, isOne: boolean): Promise<void> {
    await done(await this.ask(isOne ? 'PUT' : 'DELETE', `${pathOf(id)}/instructor`))
  }

  async signOut(id: string): Promise<void> {
    await done(await this.ask('DELETE', `${pathOf(id)}/sessions`))
  }

  /** @returns what deleting all of these accounts does */
  async deletionOf(ids: string[]): Promise<Deletion> {
    return json(await this.ask('POST', '/deletion', { ids }))
  }

  /** Deletes an account, unless it is gone already. */
  async remove(id: string): Promise<void> {
    const response = await this.ask('DELETE', pathOf(id))
    if (response.status !== 404) await done(response)
  }

  /** @returns the projects that someone owns, the last changed first */
  async projects(id: string): Promise<AccountProject[]> {
    const response =
      await this.ask('GET', `${pathOf(id)}/projects`, undefined, ANSWER_TIMEOUT_MS)
    return (await json<{ projects: AccountProject[] }>(response)).projects
  }

  /**
   * The server's log says that one looks at them.
   * @returns the files of a project of someone, which nobody can change this way
   */
  filesOf(id: string, project: string): Pick<FS, 'getFileList' | 'loadFile' | 'loadBytes'> {
    return ServerFileSystem.create(
      `${this.serverUrl}/admin/accounts${pathOf(id)}/projects${pathOf(project)}`)
  }

  /**
   * Has the server's log say that one takes all files of someone.
   * @returns the projects that have them
   */
  async takeAll(id: string): Promise<AccountProject[]> {
    const response = await this.ask('POST', `${pathOf(id)}/zip`)
    return (await json<{ projects: AccountProject[] }>(response)).projects
  }

  /** @returns the newest entries of the log that `query` asks for, or undefined as above */
  async log({ kinds = [], person, since, before }: LogQuery): Promise<LogPart | undefined> {
    const query = new URLSearchParams([
      ...kinds.map((kind) => ['kind', kind]),
      ...(person === undefined ? [] : [['person', person]]),
      ...(since === undefined ? [] : [['since', since]]),
      ...(before === undefined
        ? []
        : [['before', before.at], ['beforeId', before.id.toString()]]),
    ])
    return this.look(`/admin/log?${query.toString()}`)
  }

  /**
   * Takes a copy of the whole database, which can take minutes.
   * @param password that of whoever asks for it
   * @param signal ends it
   * @returns it, as `server-restore` takes it
   * @throws unless all of it is there
   */
  async copyDatabase(password: string, signal: AbortSignal): Promise<Blob> {
    const response = await accepted(
      await ask('POST', `${this.serverUrl}/admin/database/copy`, { password }, signal))
    try {
      const copy = await response.blob()
      // Which fails for one that was cut short. A proxy on the way can have hidden that.
      await copy.stream()
        .pipeThrough(new DecompressionStream('gzip'))
        .pipeTo(new WritableStream(), { signal })
      return copy
    } catch {
      throw new Error('The copy broke off, so it is not kept. Try again.')
    }
  }

  /**
   * Sets the notice for everyone, in place of the last one.
   * @param endsAt when it ends by itself, or null if it does not
   */
  async setNotice(text: string, endsAt: Date | null): Promise<void> {
    await this.changeNotice('PUT', { text, endsAt })
  }

  async removeNotice(): Promise<void> {
    await this.changeNotice('DELETE')
  }

  private async changeNotice(method: string, body?: unknown) {
    const signal = AbortSignal.timeout(CHANGE_TIMEOUT_MS)
    await accepted(await ask(method, `${this.serverUrl}/admin/notice`, body, signal))
  }

  /** Asks for something to show, for which a page waits. */
  private async look<T>(path: string): Promise<T | undefined> {
    const response = await ask(
      'GET', this.serverUrl + path, undefined, AbortSignal.timeout(ANSWER_TIMEOUT_MS))
    return response.status === 403 ? undefined : json<T>(response)
  }

  /** Asks something about accounts, but not for ever. */
  private ask(method: string, path: string, body?: unknown, timeoutMs = CHANGE_TIMEOUT_MS) {
    return ask(
      method, `${this.serverUrl}/admin/accounts${path}`, body, AbortSignal.timeout(timeoutMs))
  }
}

const pathOf = (id: string) => `/${encodeURIComponent(id)}`

/** The statuses that say no for one account, and not for whoever asks. */
const REFUSALS = new Set([400, 404, 409])

/** Throws what the server says if it did not do that. */
async function done(response: Response): Promise<Response> {
  if (!REFUSALS.has(response.status)) return accepted(response)
  throw new RefusedError(((await response.json()) as { error: string }).error)
}

const json = async <T>(response: Response) => (await (await done(response)).json()) as T
