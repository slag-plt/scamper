/**
 * Whose files this page shows.
 *
 * The session is the browser's. Once someone else signs in in another tab, the
 * server takes what this page asks for as theirs. So the page says whose it is
 * meant to be, and the server refuses it for anyone else.
 */
let account: string | null = null

/** The header that says whose files a request is about. */
export const ACCOUNT_HEADER = 'Scamper-Account'

/** @param id the id of whoever is signed in, or null if there are no accounts */
export function setAccount(id: string | null): void {
  account = id
}

/** @returns the id of whose files this page shows, or null if there are no accounts */
export function getAccount(): string | null {
  return account
}
