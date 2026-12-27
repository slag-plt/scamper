import type { AccountEntry } from './admin'
import { accepted, ask } from './ask-server'
import { ANSWER_TIMEOUT_MS } from './unreachable'

/** What administrators do on the server (#920). See `admin-routes.ts` there. */
export class ServerAdmin {
  /** @param serverUrl the address of the server's API, e.g. `/api/v1` */
  constructor(private readonly serverUrl: string) {}

  /** @returns every account, or undefined if whoever is signed in is no administrator */
  async accounts(): Promise<AccountEntry[] | undefined> {
    // A page waits for this before it shows anything.
    const signal = AbortSignal.timeout(ANSWER_TIMEOUT_MS)
    const response = await ask('GET', `${this.serverUrl}/admin/accounts`, undefined, signal)
    if (response.status === 403) return undefined
    return ((await (await accepted(response)).json()) as { accounts: AccountEntry[] }).accounts
  }
}
