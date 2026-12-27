import type { ListView } from './account-list'

/** What the browser keeps with this page in its history, also while it loads it again. */
interface PageState {
  /** How the list was, for the back button. */
  accountList?: ListView
  /** What was done before one was signed out in the middle of it. */
  cutOff?: string
  /** The notice for everyone that one was writing then. */
  notice?: { text: string; end: string }
}

export const pageState = (): PageState => (window.history.state as PageState | null) ?? {}

export function keepInPage(state: PageState): void {
  window.history.replaceState({ ...pageState(), ...state }, '')
}
