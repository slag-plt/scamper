import { accepted, ask } from './ask-server'
import type { LabInvitation } from './labs'
import { ANSWER_TIMEOUT_MS } from './unreachable'

/** Labs (#904), which only a server has. See `lab-routes.ts` there. */
export class ServerLabs {
  /** @param serverUrl the address of the server's API, e.g. `/api/v1` */
  constructor(private readonly serverUrl: string) {}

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
