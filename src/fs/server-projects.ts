import type { Backend } from './backend'
import { projectUrl, serverBackend } from '.'
import type { ProjectEntry, ProjectFiles, Projects } from './projects'
import { NotSignedInError } from './session'
import { ANSWER_TIMEOUT_MS, fetchServer } from './unreachable'

/** The projects of an account, on the server (#903). See `routeProjects` there. */
export class ServerProjects implements Projects {
  /** @param serverUrl the address of the server's API, e.g. `/api/v1` */
  constructor(private readonly serverUrl: string) {}

  private async request(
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
    if (!response.ok) throw new Error(await reasonOf(response))
    return response
  }

  private get root(): string {
    return `${projectUrl(this.serverUrl)}/projects`
  }

  private addressOf(id: string): string {
    return projectUrl(this.serverUrl, { id })
  }

  async list(): Promise<ProjectEntry[]> {
    // A page waits for this before it shows anything.
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    const response = await this.request('GET', this.root, undefined, signal)
    return ((await response.json()) as { projects: ProjectEntry[] }).projects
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
    const project = (await this.list()).find((entry) => entry.id === id)
    return project && serverBackend(this.serverUrl, project)
  }

  async openScratch(): Promise<Backend> {
    return serverBackend(this.serverUrl, (await this.list()).find((entry) => entry.isScratch))
  }
}

/** @returns what the server says about a request that it refused */
async function reasonOf(response: Response): Promise<string> {
  const body = (await response.json().catch(() => ({}))) as { error?: string; taken?: string }
  if (body.taken !== undefined) return `There is a file called ${body.taken} already`
  return body.error ?? `The server answered ${response.status}.`
}
