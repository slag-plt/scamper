import { modalAlert, modalPrompt, type PromptOptions } from './composables/use-modals'

/** As on the server, which refuses a longer one (`server/src/api.ts`). */
export const MAX_NAME_LENGTH = 255

/** @returns why a project cannot have the name `name`, or null if it can */
export const problemWithProjectName = (name: string) => problemWithName(name, 'project')

function problemWithName(name: string, what: 'project' | 'lab'): string | null {
  if (name === '') return `A ${what} needs a name.`
  return name.length > MAX_NAME_LENGTH
    ? `The name of a ${what} can have up to ${MAX_NAME_LENGTH.toString()} characters.`
    : null
}

/** @returns the name for a project that was typed, or null if there is none */
export const askForProjectName = (options: PromptOptions) => askForName(options, 'project')

/** The same for a lab (#904), whose name the projects have that students start. */
export const askForLabName = (options: PromptOptions) => askForName(options, 'lab')

async function askForName(options: PromptOptions, what: 'project' | 'lab') {
  const typed = await modalPrompt(options)
  if (typed === null) return null
  const name = typed.trim()
  const problem = problemWithName(name, what)
  if (problem === null) return name
  await modalAlert({ message: problem })
  return null
}

/** What a new project is asked for with. */
export const NEW_PROJECT_PROMPT = {
  title: 'New project',
  message: 'Enter a name for your new project, such as that of a lab.',
  confirmLabel: 'Create',
}
