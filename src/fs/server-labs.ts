import { accepted, ask } from './ask-server'
import type { Instructor, LabDetail, LabEntry, LabInvitation } from './labs'
import { ANSWER_TIMEOUT_MS } from './unreachable'

/** Labs (#904), which only a server has. See `lab-routes.ts` there. */
export class ServerLabs {
  /** @param serverUrl the address of the server's API, e.g. `/api/v1` */
  constructor(private readonly serverUrl: string) {}

  /** @param path what comes after `labs` in the address */
  private async request(
    method: string,
    path: string,
    body?: unknown,
    signal?: AbortSignal,
  ): Promise<Response> {
    return accepted(await ask(method, `${this.serverUrl}/labs${path}`, body, signal))
  }

  // ---------- for instructors ----------

  /** @returns whether whoever is signed in may make labs, and those that they run */
  async list(): Promise<{ isInstructor: boolean; labs: LabEntry[] }> {
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    const response = await this.request('GET', '', undefined, signal)
    return (await response.json()) as { isInstructor: boolean; labs: LabEntry[] }
  }

  /** @returns a lab with its groups, or undefined if they do not run it (any more) */
  async describe(id: string): Promise<LabDetail | undefined> {
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    // The id is from the page's address, and can be anything.
    const address = `${this.serverUrl}/labs/${encodeURIComponent(id)}`
    const response = await ask('GET', address, undefined, signal)
    if (response.status === 404) return undefined
    return (await (await accepted(response)).json()) as LabDetail
  }

  /**
   * Makes a lab, with a link.
   * @param starter the id of a project of one's own, whose files students start with
   */
  async create(name: string, starter: string | null): Promise<void> {
    await this.request('POST', '', { name, starter })
  }

  async rename(id: string, name: string): Promise<void> {
    await this.request('PATCH', `/${id}`, { name })
  }

  async setStarter(id: string, starter: string | null): Promise<void> {
    await this.request('PATCH', `/${id}`, { starter })
  }

  /** Makes a new link, with which students can start. */
  async renewLink(id: string): Promise<void> {
    await this.request('PUT', `/${id}/link`)
  }

  /** Has nobody else start. */
  async endLink(id: string): Promise<void> {
    await this.request('DELETE', `/${id}/link`)
  }

  /** Deletes a lab, but not what students have started from it. */
  async remove(id: string): Promise<void> {
    await this.request('DELETE', `/${id}`)
  }

  /** @returns the instructors who help with it then */
  async addStaff(id: string, email: string): Promise<Instructor[]> {
    const response = await this.request('PUT', `/${id}/staff`, { email })
    return ((await response.json()) as { staff: Instructor[] }).staff
  }

  async removeStaff(id: string, userId: string): Promise<void> {
    await this.request('DELETE', `/${id}/staff/${encodeURIComponent(userId)}`)
  }

  // ---------- for students ----------

  /**
   * @param link the secret part of a lab's link
   * @returns what it leads to, or undefined if that is nowhere, as once it has ended
   */
  async invitation(link: string): Promise<LabInvitation | undefined> {
    // A page waits for this before it shows anything.
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    const response = await ask('POST', `${this.serverUrl}/labs/link`, { link }, signal)
    if (response.status === 404) return undefined
    return (await (await accepted(response)).json()) as LabInvitation
  }

  /** @returns the id of one's own project of that lab, which is made if there is none */
  async start(link: string): Promise<string> {
    const response = await accepted(await ask('POST', `${this.serverUrl}/labs/start`, { link }))
    return ((await response.json()) as { id: string }).id
  }
}
