import { computed, onMounted, onUnmounted, reactive, ref, shallowRef } from 'vue'

import { announceAccountChange, onAccountChange } from '../web/account-change'
import { changeName, signInWithPassword, signOut } from '../web/auth-client'
import { forgetAccount, leaveFor, PROJECTS_PAGE } from '../web/page-project'
import { restart, type ServerSession } from '../web/server-session'
import { maySignOut } from '../web/signing-out'
import type { Turns } from '../web/turns'
import { UnsavedEdits } from '../web/unsaved-edits'

/** Who is signed in to a page beside the IDE, and what they can do about that there. */
export type Account = ReturnType<typeof useAccount>

/** @param turns what the page does to the account, which leaving it waits for */
export function useAccount(turns: Turns) {
  /** What the page sets once it has asked the server. */
  const session = shallowRef<ServerSession | null>(null)
  const user = computed(() => session.value?.user ?? null)
  const canSignIn = computed(() =>
    user.value === null && session.value?.methods.password === true)

  const isDialogOpen = ref(false)
  const isBusy = ref(false)
  /** What the dialog says: why it is there, or why it did not work. */
  const message = ref<string | null>(null)

  function askToSignIn(why: string | null = null) {
    message.value = why
    isDialogOpen.value = true
  }

  function askToSignInAgain() {
    askToSignIn('Your session ended. Sign in to carry on.')
  }

  function closeDialog() {
    isDialogOpen.value = false
    // Or the page would ask the same again when it is loaded the next time.
    forgetAccount()
    // Whoever was signed in is not any more, and has what is in this browser now.
    if (user.value !== null) void startAgain()
  }

  /** Loads the page again, but not in the middle of a change. */
  const startAgain = () => turns.take(() => {
    restart(true)
    return Promise.resolve()
  })

  async function signInWith(email: string, password: string) {
    if (session.value === null) return
    isBusy.value = true
    message.value = await signInWithPassword(session.value.client, email, password)
    isBusy.value = false
    if (message.value !== null) return
    announceAccountChange()
    await startAgain()
  }

  /**
   * Changes the name of whoever is signed in.
   * @throws if the server does not do so
   */
  async function rename(name: string) {
    const { value: current } = session
    if (current?.user == null) return
    await changeName(current.client, name)
    session.value = { ...current, user: { ...current.user, name } }
  }

  async function handleSignOut() {
    if (session.value === null || user.value === null) return
    if (!(await maySignOut(new UnsavedEdits(user.value.id)))) return
    if (await signOut(session.value.client)) announceAccountChange()
    leaveFor(PROJECTS_PAGE)
  }

  let stopWatching: () => void
  onMounted(() => { stopWatching = onAccountChange(() => { void startAgain() }) })
  onUnmounted(() => { stopWatching() })

  return reactive({
    session,
    user,
    canSignIn,
    isDialogOpen,
    isBusy,
    message,
    askToSignIn,
    askToSignInAgain,
    closeDialog,
    signInWith,
    rename,
    signOut: handleSignOut,
  })
}
