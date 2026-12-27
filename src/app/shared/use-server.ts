import { ref, shallowRef } from 'vue'

import { ServerProjects } from '../../fs/server-projects'
import { serverProjects, serverSession } from '../web/server-session'
import type { Account } from './use-account'

/**
 * Finds the server, for a page that is about nothing in this browser.
 * @param why what to say when asking someone to sign in
 */
export function useServer(account: Account, why: string) {
  /** What is on it, once somebody is signed in. */
  const server = shallowRef<ServerProjects | null>(null)
  /** Whether that has been found out. */
  const isKnown = ref(false)
  let hasAskedToSignIn = false

  /** Looks for it, unless it is found, and asks once to sign in. */
  async function find() {
    if (server.value !== null) return
    const found = await serverProjects()
    account.session = serverSession()
    if (found instanceof ServerProjects) server.value = found
    else if (account.canSignIn && !hasAskedToSignIn) {
      hasAskedToSignIn = true
      account.askToSignIn(why)
    }
    isKnown.value = true
  }

  return { server, isKnown, find }
}
