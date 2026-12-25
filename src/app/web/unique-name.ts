import { baseName, folderOf, nameIn } from '../../fs/fs'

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

  const base = baseName(name)
  const dot = base.lastIndexOf('.')
  const stem = nameIn(folderOf(name), dot <= 0 ? base : base.slice(0, dot))
  const extension = dot <= 0 ? '' : base.slice(dot)

  const first = `${stem} (${SUFFIX})${extension}`
  if (!taken.has(first)) return first

  for (let n = 2; ; n++) {
    const candidate = `${stem} (${SUFFIX} ${n.toString()})${extension}`
    if (!taken.has(candidate)) return candidate
  }
}
