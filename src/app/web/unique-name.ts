import { baseName, folderOf, nameIn } from '../../fs/fs'
import { splitName } from './file-names'

/** The marker added to a name that is already in use. */
const SUFFIX = 'from this browser'

/**
 * @returns a name not in `taken`, derived from `name`
 *
 * For keeping two different files that have one name, of which neither may be
 * thrown away: a file that is both in this browser and in the student's account,
 * or one that was changed here and somewhere else (#884). The copy says where it
 * came from, which is the thing they need to know to tell them apart.
 */
export function uniqueName(name: string, taken: ReadonlySet<string>): string {
  if (!taken.has(name)) return name

  const [base, extension] = splitName(baseName(name))
  const stem = nameIn(folderOf(name), base)

  const first = `${stem} (${SUFFIX})${extension}`
  if (!taken.has(first)) return first

  for (let n = 2; ; n++) {
    const candidate = `${stem} (${SUFFIX} ${n.toString()})${extension}`
    if (!taken.has(candidate)) return candidate
  }
}
