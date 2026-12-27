import { modalAlert, modalPrompt } from '../web/composables/use-modals'

/**
 * Asks whether to delete `name` for good, which takes typing it.
 * @param meaning what that does
 * @param typed what to type instead, and what that is
 */
export async function confirmDeletion(
  name: string,
  meaning: string,
  typed = { is: 'its name', text: name },
): Promise<boolean> {
  const answer = await modalPrompt({
    title: `Delete ${name} for good?`,
    message: `${meaning}\n\nTo go ahead, type ${typed.is}: ${typed.text}`,
    confirmLabel: 'Delete for Good',
    danger: true,
  })
  if (answer === null) return false
  if (answer.trim() === typed.text.trim()) return true
  await modalAlert({ message: `That is not ${typed.is}. Nothing was deleted.` })
  return false
}
