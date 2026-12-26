/**
 * How the tabs of one browser hear of each other's signing in and out, which goes
 * for all of them. If one does not, the server refuses it (see `src/fs/account.ts`).
 */

// Not `scamper.`, which is for the settings that `files.html` can reset.
const KEY = 'scamper-account-changed'

/** Tells the other tabs that someone has signed in or out in this one. */
export function announceAccountChange(): void {
  try {
    localStorage.setItem(KEY, Date.now().toString())
  } catch {
    // Then the server tells them, at their next request.
  }
}

/**
 * Calls `listener` when someone signs in or out in another tab.
 * @returns a function that stops that
 */
export function onAccountChange(listener: () => void): () => void {
  const onStorage = (e: StorageEvent) => {
    if (e.key === KEY && e.newValue !== null) listener()
  }
  window.addEventListener('storage', onStorage)
  return () => { window.removeEventListener('storage', onStorage) }
}
