import type { Backend } from './backend'
import { projectUrl, serverBackend } from '.'
import { accepted, ask } from './ask-server'
import type {
  Access,
  JoinedProject,
  ProjectEntry,
  ProjectFiles,
  ProjectInvitation,
  Projects,
  Sharing,
} from './projects'
import { ServerLabs } from './server-labs'
import { ANSWER_TIMEOUT_MS } from './unreachable'

/** The projects of an account, on the server (#903). See `routeProjects` there. */
export class ServerProjects implements Projects {
  /** The labs that they are started from (#904). */
  readonly labs: ServerLabs

  /** @param serverUrl the address of the server's API, e.g. `/api/v1` */
  constructor(readonly serverUrl: string) {
    this.labs = new ServerLabs(serverUrl)
  }

  private async request(...asked: Parameters<typeof ask>): Promise<Response> {
    return accepted(await ask(...asked))
  }

  private get root(): string {
    return `${this.serverUrl.replace(/\/+$/, '')}/projects`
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
    const scratch = (await this.list()).find((entry) => entry.isScratch)
    if (scratch === undefined) throw new Error('The server has no Scratch project for this account')
    return serverBackend(this.serverUrl, scratch)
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

  /**
   * Takes one's own project out of the lab that it was started from (#904).
   * @throws Error while the lab's link works
   */
  async takeOut(id: string): Promise<void> {
    await this.request('DELETE', `${this.addressOf(id)}/lab`)
  }

  // ---------- those of others ----------

  /**
   * @param link the secret part of a link to a project
   * @returns what it leads to, or undefined if that is nowhere, as once it has ended
   */
  invitation(link: string): Promise<ProjectInvitation | undefined> {
    return this.follow('link', link)
  }

  /**
   * Becomes a member of the project that a link is to.
   * @returns the project, or undefined as for `invitation`
   */
  join(link: string): Promise<JoinedProject | undefined> {
    return this.follow('join', link)
  }

  private async follow<T>(what: 'link' | 'join', link: string): Promise<T | undefined> {
    // As for the list.
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    const response = await ask('POST', `${this.root}/${what}`, { link }, signal)
    if (response.status === 404) return undefined
    return (await (await accepted(response)).json()) as T
  }

  /** Gives up a project of someone else's, who keeps it. */
  async leave(id: string): Promise<void> {
    await this.request('DELETE', `${this.addressOf(id)}/membership`)
  }
}
