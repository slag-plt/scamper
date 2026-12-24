import { docRegistry, libraryIncludes } from '../../lib'
import type { FunctionDoc } from '../../scheme/docstring/docstring'
import { functionDocName } from '../../scheme/docstring/render'

/**
 * The modules the docs cover, in presentation order (prelude first as the
 * default and most common). "runtime" is LPM-internal plumbing, not
 * user-facing, so it is deliberately excluded.
 */
export const moduleOrder = [
  'prelude', 'image', 'color', 'drawing', 'scene', 'lab', 'music', 'test',
  'gradescope', 'audio', 'html', 'reactive', 'data', 'rex', 'file',
  'tree', 'section', 'renderer',
]

/** A documented function, together with the module it came from. */
export interface LibEntry {
  module: string
  doc: FunctionDoc
}

/**
 * A stable id for an entry. Some names -- `drawing?`, `html?`, `button?` and
 * friends -- are exported by more than one module, so the module has to be
 * part of the id for anchors and list keys to stay unique.
 */
export function entryId(entry: LibEntry): string {
  return `${entry.module}-${functionDocName(entry.doc)}`
}

/**
 * What `module` itself documents. A library that includes others also provides
 * theirs, but the docs leave those out here and list them under their own.
 */
export function moduleEntries(module: string): Map<string, FunctionDoc> {
  const included = (libraryIncludes.get(module) ?? []).map((m) => docRegistry().get(m))
  return new Map(
    [...(docRegistry().get(module) ?? [])].filter(
      ([name, doc]) => !included.some((docs) => docs?.get(name) === doc),
    ),
  )
}

/** Every documented function across every module, in module order. */
export function allEntries(): LibEntry[] {
  return moduleOrder.flatMap((module) =>
    [...moduleEntries(module).values()].map((doc) => ({ module, doc })),
  )
}
