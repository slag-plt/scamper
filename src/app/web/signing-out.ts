import { modalConfirm } from './composables/use-modals'
import type { UnsavedEdits } from './unsaved-edits'

/**
 * Asks about edits that other pages have not saved, which signing out leaves in this
 * browser.
 * @returns whether to go ahead
 */
export async function maySignOut(unsavedEdits: UnsavedEdits | null): Promise<boolean> {
  const names = unsavedEdits?.earlier().map(({ filename }) => filename) ?? []
  if (names.length === 0) return true
  return modalConfirm({
    title: 'Sign out before everything is saved?',
    message:
      `Changes to ${[...new Set(names)].join(', ')} in another tab are not saved yet. If ` +
      'you sign out now, they stay in this browser, and are saved the next time you sign ' +
      'in on this computer.',
    confirmLabel: 'Sign out',
  })
}
