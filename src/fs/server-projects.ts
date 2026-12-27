import type { Backend } from './backend'
import { projectUrl, serverBackend } from '.'
import type { Access, ProjectEntry, ProjectFiles, Projects, Sharing } from './projects'
import { NotSignedInError } from './session'
import { ANSWER_TIMEOUT_MS, fetchServer } from './unreachable'

/** The projects of an account, on the server (#903). See `routeProjects` there. */
export class ServerProjects implements Projects {
  /** @param serverUrl the address of the server's API, e.g. `/api/v1` */
  constructor(private readonly serverUrl: string) {}

  private async request(...asked: Parameters<typeof ask>): Promise<Response> {
    return accepted(await ask(...asked))
  }

  private get root(): string {
    return `${projectUrl(this.serverUrl)}/projects`
  }

  private addressOf(id: string): string {
    return projectUrl(this.serverUrl, { id })
  }

  // A page waits for these two before it shows anything.

  async list(): Promise<ProjectEntry[]> {
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    const response = await this.request('GET', this.root, undefined, signal)
    return ((await response.json()) as { projects: ProjectEntry[] }).projects
  }

  async find(id: string): Promise<ProjectEntry | undefined> {
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    const response = await ask('GET', this.addressOf(id), undefined, signal)
    if (response.status === 404) return undefined
    return (await (await accepted(response)).json()) as ProjectEntry
  }

  async create(name: string, files?: ProjectFiles): Promise<string> {
    const response = await this.request('POST', this.root, { name, from: files })
    return ((await response.json()) as { id: string }).id
  }

  async copyFiles(id: string, files: Omit<ProjectFiles, 'move'>): Promise<void> {
    await this.request('POST', `${this.addressOf(id)}/files`, { from: files })
  }

  async rename(id: string, name: string): Promise<void> {
    await this.request('PATCH', this.addressOf(id), { name })
  }

  async setArchived(id: string, isArchived: boolean): Promise<void> {
    await this.request(isArchived ? 'PUT' : 'DELETE', `${this.addressOf(id)}/archived`)
  }

  async remove(id: string): Promise<void> {
    await this.request('DELETE', this.addressOf(id))
  }

  async open(id: string): Promise<Backend | undefined> {
    const project = await this.find(id)
    return project && serverBackend(this.serverUrl, project)
  }

  async openScratch(): Promise<Backend> {
    return serverBackend(this.serverUrl, (await this.list()).find((entry) => entry.isScratch))
  }

  // ---------- sharing one's own ----------

  /** @returns whom the project `id` is shared with, as after each change of that below */
  sharingOf(id: string): Promise<Sharing> {
    return this.sharing('GET', id)
  }

  addLink(id: string, access: Access): Promise<Sharing> {
    return this.sharing('PUT', id, `/links/${access}`)
  }

  /** Ends a link. Those who have followed it keep the project. */
  removeLink(id: string, access: Access): Promise<Sharing> {
    return this.sharing('DELETE', id, `/links/${access}`)
  }

  /** Takes the project from one person. That ends its links as well. */
  removeMember(id: string, user: string): Promise<Sharing> {
    return this.sharing('DELETE', id, `/members/${encodeURIComponent(user)}`)
  }

  /** Ends its links, and takes the project from everyone else. */
  stopSharing(id: string): Promise<Sharing> {
    return this.sharing('DELETE', id)
  }

  private async sharing(method: string, id: string, what = ''): Promise<Sharing> {
    const response = await this.request(method, `${this.addressOf(id)}/sharing${what}`)
    return (await response.json()) as Sharing
  }

  // ---------- those of others ----------

  /**
   * Becomes a member of the project that a link is to.
   * @param link the secret part of it
   * @returns the project's id, or undefined if the link leads nowhere, as once it has ended
   */
  async join(link: string): Promise<string | undefined> {
    // As for the list.
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    const response = await ask('POST', `${this.root}/join`, { link }, signal)
    if (response.status === 404) return undefined
    const joined = (await (await accepted(response)).json()) as { id: string }
    return joined.id
  }

  /** Gives up a project of someone else's, who keeps it. */
  async leave(id: string): Promise<void> {
    await this.request('DELETE', `${this.addressOf(id)}/membership`)
  }
}

/** Asks the server something, as whoever is signed in. */
async function ask(
  method: string,
  url: string,
  body?: unknown,
  signal?: AbortSignal,
): Promise<Response> {
  const response = await fetchServer(url, {
    method,
    signal,
    credentials: 'include',
    headers: body === undefined ? undefined : { 'Content-Type': 'application/json' },
    body: body === undefined ? undefined : JSON.stringify(body),
  })
  if (response.status === 401) throw new NotSignedInError()
  return response
}

/** @returns `response`, or else throws what the server says about what it refused */
async function accepted(response: Response): Promise<Response> {
  if (response.ok) return response
  const body = (await response.json().catch(() => ({}))) as { error?: string; taken?: string }
  throw new Error(
    body.taken !== undefined
      ? `There is a file called ${body.taken} already`
      : body.error ?? `The server answered ${response.status}.`)
}
