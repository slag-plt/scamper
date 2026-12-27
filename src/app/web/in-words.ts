import type { ProjectEntry, ProjectLab } from '../../fs/projects'

const and = new Intl.ListFormat('en', { type: 'conjunction' })

/** How many are named before the rest are only counted. */
const MAX_NAMED = 3

/** @returns `names` as in "Ann, Ben, Cleo, Dan, and Eve", however many there are */
export const allInWords = (names: readonly string[]) => and.format(names)

/** @returns `names` as in "Ben, Cleo, and Dan", or "Ben, Cleo, Dan, and 4 others" */
export function inWords(names: readonly string[]): string {
  const more = names.length - MAX_NAMED
  // One more takes no more room than saying that there is one more.
  return allInWords(more <= 1
    ? names
    : [...names.slice(0, MAX_NAMED), `${more.toString()} others`])
}

type Shown = Pick<ProjectEntry, 'role' | 'owner' | 'others' | 'lab'>

/** @returns whether there is nothing to say of who has `project`, which only its owner does */
export function isPrivate({ role, others, lab }: Shown): boolean {
  return role === 'owner' && others.length === 0 && lab === undefined
}

/**
 * @param seenBy says which instructors see it, if any do
 * @returns who has `project` besides whoever asks, and who sees it, as in "from Cleo, with
 *          Ben, view only · Hart can see this"
 */
function peopleOf({ role, owner, others, lab }: Shown, seenBy: (lab: ProjectLab) => string) {
  // The others begin with the owner, unless that is who asks.
  const rest = role === 'owner' ? others : others.slice(1)
  const parts = [
    ...(role === 'owner' ? [] : [`from ${owner}`]),
    ...(rest.length === 0 ? [] : [`with ${inWords(rest)}`]),
    ...(role === 'view' ? ['view only'] : []),
  ]
  const seen = lab === undefined
    ? ''
    : lab.instructors.length === 0
      ? `${lab.name} · no instructor can see this now`
      : seenBy(lab)
  return [parts.join(', '), seen].filter((part) => part !== '').join(' · ') || 'only you'
}

/** @returns who has `project`, for a list, as in "with Ben · Lab 3, seen by Prof. Hart" */
export const whoHas = (project: Shown): string =>
  peopleOf(project, ({ name, instructors }) => `${name}, seen by ${inWords(instructors)}`)

/** @returns the same for the project that is open: "with Ben · Prof. Hart can see this" */
export const whoCanSee = (project: Shown): string =>
  peopleOf(project, ({ instructors }) => `${inWords(instructors)} can see this`)
