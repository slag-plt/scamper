import type { AccountProject } from '../../fs/admin'
import { allInWords } from '../web/in-words'

/**
 * @returns who has a project besides its owner, as in "Ben Ito (may edit) and Cleo Marsh
 *          (may view)", or null if nobody does
 */
export const whoElse = ({ members }: AccountProject): string | null =>
  members.length === 0
    ? null
    : allInWords(members.map(({ name, access }) => `${name} (may ${access})`))

/** @returns the lab that a project is from, and who sees it there, or null if it is from none */
export function labOf({ lab }: AccountProject): string | null {
  if (lab === undefined) return null
  return lab.instructors.length === 0
    ? `From ${lab.name}, which nobody runs now`
    : `From ${lab.name}, seen by ${allInWords(lab.instructors)}`
}
