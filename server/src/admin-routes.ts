import { methodNotAllowed, type ApiResponse } from './replies'
import type { Accounts } from './stores'

/** A request of an administrator, or of someone who is signed in and would like to be one. */
export interface AdminRequest {
  method: string
  /** What comes after `admin` in its address: nothing, or `/` and the rest. */
  path: string
  userId: string
}

/** Dispatches what administrators do (#920). For anyone else, all of it is a 403. */
export async function routeAdmin(
  { method, path, userId }: AdminRequest,
  accounts: Accounts,
): Promise<ApiResponse> {
  if (!(await accounts.isAdministrator(userId))) {
    return { status: 403, body: { error: 'Only an administrator can do that' } }
  }

  if (path === '/accounts') {
    return method === 'GET'
      ? { status: 200, body: { accounts: await accounts.list() } }
      : methodNotAllowed(method)
  }

  return { status: 404, body: { error: 'No such endpoint' } }
}
