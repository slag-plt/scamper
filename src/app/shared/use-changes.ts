import { nextTick, ref } from 'vue'

import { isNotSignedIn } from '../../fs/session'
import { allModalsAnswered, modalAlert } from '../web/composables/use-modals'
import type { Turns } from '../web/turns'
import type { Account } from './use-account'
import { messageOf } from './use-fresh'

/**
 * Does what one asks for on a page with a list, and says how it went.
 * @param turns one after the other, since copying many files can take a while
 * @param refresh asks for the list again
 * @param stays a button that is always there
 */
export function useChanges(
  account: Account,
  turns: Turns,
  refresh: () => Promise<void>,
  stays: () => Pick<HTMLElement, 'focus'> | null,
) {
  /** What was done last, which a screen reader reads out. */
  const notice = ref('')

  /**
   * Changes something, and then shows what it is like now.
   * @param doing what `action` does, as in "Deleting lab 3"
   * @param done what to say afterwards
   */
  async function change(doing: string, action: () => Promise<void>, done = '') {
    await update(await turns.take(() => announce(doing, action, done)))
  }

  /** Does `action`, and says how it goes. @returns what had the focus by the end of it */
  async function announce(doing: string, action: () => Promise<void>, done: string) {
    notice.value = `${doing}…`
    try {
      await action()
      notice.value = done
    } catch (e) {
      notice.value = ''
      reportChange(doing, e)
    }
    // The message that says so has it only a moment later.
    return document.activeElement
  }

  /** Says why `doing` something did not work. */
  function reportChange(doing: string, e: unknown) {
    if (isNotSignedIn(e)) account.askToSignInAgain()
    else void modalAlert({ title: `${doing} did not work`, message: messageOf(e) })
  }

  /**
   * Asks for the list again, and puts the focus on a button that stays, if it was in a row
   * that is gone then (#898). Someone who has clicked on the page meanwhile stays there.
   * @param focused what had it
   */
  async function update(focused = document.activeElement) {
    await refresh()
    // A message gives it back when it closes, but not to a row that is gone.
    await allModalsAnswered()
    await nextTick()
    const isGone = focused?.isConnected === false
    if (isGone && document.activeElement === document.body) stays()?.focus()
  }

  return { notice, change, announce, reportChange, update }
}
