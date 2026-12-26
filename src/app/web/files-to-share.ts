import {
  baseName,
  folderOf,
  isBinaryName,
  isUserFile,
  type FileEntry,
} from '../../fs/fs'
import type { ScamperDiagnostic } from '../../scheme/diagnostic'
import { parseProgramFromSource } from '../../scheme/lezer-bridge'
import { fileImportStmts } from '../../scheme/symbol-db'

/** What goes along with a file that is shared out of Scratch (#903), by full names. */
export interface FilesToShare {
  /** What it imports, and what that imports. It cannot run without these. */
  imported: string[]
  /** What else is in its folder, or below that and named by a program, such as a picture. */
  others: { name: string; isNamed: boolean }[]
}

/**
 * @param files all files of the project
 * @param read gives the text of a file
 * @returns what goes along with `filename`. Those of the others that a program names, as
 *          it does to load them, are `isNamed`.
 */
export async function filesToShare(
  filename: string,
  files: readonly FileEntry[],
  read: (name: string) => Promise<string>,
): Promise<FilesToShare> {
  const names = files.filter(isUserFile).map(({ name }) => name)
  const sources = new Map<string, string>()
  const visit = async (name: string) => {
    if (sources.has(name) || !names.includes(name) || isBinaryName(name)) return
    const source = await read(name)
    sources.set(name, source)
    for (const imported of importsOf(name, source)) await visit(imported)
  }
  await visit(filename)

  const folder = filename.slice(0, filename.length - baseName(filename).length)
  const isNamed = (name: string) =>
    [...sources.values()].some((source) => source.includes(`"${name.slice(folder.length)}"`))
  return {
    imported: [...sources.keys()].filter((name) => name !== filename),
    others: names
      .filter((name) => name.startsWith(folder) && name !== filename && !sources.has(name))
      .map((name) => ({ name, isNamed: isNamed(name) }))
      .filter((file) => file.isNamed || folderOf(file.name) === folderOf(filename)),
  }
}

/** @returns the files that `source` imports, also if it does not parse */
function importsOf(filename: string, source: string): string[] {
  const ignored: ScamperDiagnostic[] = []
  const program = parseProgramFromSource(ignored, source, { folder: folderOf(filename) })
  return fileImportStmts(program).map(({ module }) => module)
}
