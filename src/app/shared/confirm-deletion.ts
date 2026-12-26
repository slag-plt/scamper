import { modalAlert, modalPrompt } from '../web/composables/use-modals'

/**
 * Asks whether to delete `name` for good, which takes typing it.
 * @param meaning what that does
 */
export async function confirmDeletion(name: string, meaning: string): Promise<boolean> {
  const typed = await modalPrompt({
    title: `Delete ${name} for good?`,
    message: `${meaning}\n\nTo go ahead, type its name: ${name}`,
    confirmLabel: 'Delete for Good',
    danger: true,
  })
  if (typed === null) return false
  if (typed.trim() === name.trim()) return true
  await modalAlert({ message: `That is not its name, so ${name} was not deleted.` })
  return false
}
