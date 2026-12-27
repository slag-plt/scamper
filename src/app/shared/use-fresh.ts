import { onMounted, onUnmounted, ref } from 'vue'

import { isNotSignedIn } from '../../fs/session'
import { isUnreachable } from '../../fs/unreachable'
import { oneAtATime } from '../web/turns'
import type { Account } from './use-account'

/** How long to wait before asking a server again that did not answer. */
const RETRY_MS = 3000

/**
 * Keeps what a page shows up to date. It is asked for as the page opens, when one comes
 * back to it, and again and again while the server does not answer.
 * @param show asks for it, and shows it
 * @param describe says that this did not work, for the reason given
 */
export function useFresh(
  account: Account,
  show: () => Promise<void>,
  describe: (reason: string) => string,
) {
  const isAway = ref(false)
  const error = ref<string | null>(null)
  let retry: ReturnType<typeof setTimeout> | undefined
  let last = 0

  /** Does `action`, and says so if there is nothing to show then, or nothing up to date. */
  async function attempt(action: () => Promise<void>) {
    const number = ++last
    // How this went says nothing any more once another has begun.
    const isOutdated = () => number !== last
    clearTimeout(retry)
    try {
      await action()
      if (isOutdated()) return
      isAway.value = false
      error.value = null
    } catch (e) {
      if (isOutdated()) return
      isAway.value = isUnreachable(e)
      if (isAway.value) retry = setTimeout(() => { void refresh() }, RETRY_MS)
      else if (isNotSignedIn(e)) account.askToSignInAgain()
      else error.value = describe(messageOf(e))
    }
  }

  const refresh = oneAtATime(() => attempt(show))

  // Another tab, or someone else, can have changed it.
  const onFocus = () => {
    // Which would replace what the dialog says, as after a wrong password.
    if (!account.isDialogOpen) void refresh()
  }
  const onPageShow = (e: PageTransitionEvent) => { if (e.persisted) void refresh() }

  onMounted(() => {
    window.addEventListener('focus', onFocus)
    window.addEventListener('pageshow', onPageShow)
    void refresh()
  })
  onUnmounted(() => {
    window.removeEventListener('focus', onFocus)
    window.removeEventListener('pageshow', onPageShow)
    clearTimeout(retry)
  })

  return { isAway, error, refresh, attempt }
}

export const messageOf = (e: unknown) => (e instanceof Error ? e.message : String(e))
