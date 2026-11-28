import { ref, shallowRef, type Ref, type ShallowRef } from 'vue'
import { tokenizeAndParse } from '../../../scheme'
import {
  buildAstTree,
  describeAstTree,
  type AstTreeNode,
} from '../../../scheme/ast-tree'

/** What the syntax tree panel shows: a program's tree, or why there is none. */
export type AstSnapshot =
  | { kind: 'tree'; nodes: AstTreeNode[]; description: string }
  | { kind: 'error'; message: string }

/** The syntax tree of `src`, or the first reason it does not parse. */
export function snapshotOf(src: string): AstSnapshot {
  const { program, diagnostics } = tokenizeAndParse(src)
  if (program === undefined) {
    const first = diagnostics.at(0)
    const begin = first?.range?.begin
    // Worded as the output pane words a location.
    const where =
      begin === undefined || begin.line < 0
        ? ''
        : ` (line ${String(begin.line)}, column ${String(begin.col)})`
    return {
      kind: 'error',
      message: `${first?.message ?? 'The program could not be parsed.'}${where}`,
    }
  }
  const nodes = buildAstTree(program, src)
  return { kind: 'tree', nodes, description: describeAstTree(nodes) }
}

export interface SyntaxTree {
  /** The tree on show, or null while the panel is closed. */
  readonly snapshot: Readonly<ShallowRef<AstSnapshot | null>>
  /** True once the file has been edited since the snapshot was taken. */
  readonly isStale: Readonly<Ref<boolean>>
  /** Takes a fresh snapshot of `src`, which opens the panel if it was closed. */
  take: (src: string) => void
  /** Notes that the file changed under an open snapshot. */
  noteEdit: () => void
  close: () => void
}

/**
 * The syntax tree panel's state: a snapshot of the file, taken when asked for.
 *
 * A snapshot rather than a live view because the tree is navigated by
 * keyboard: rebuilding it on every keystroke would pull it out from under a
 * screen reader. An edit marks it stale instead, as the output pane does.
 */
export function useSyntaxTree(): SyntaxTree {
  const snapshot = shallowRef<AstSnapshot | null>(null)
  const isStale = ref(false)
  return {
    snapshot,
    isStale,
    take: (src) => {
      snapshot.value = snapshotOf(src)
      isStale.value = false
    },
    noteEdit: () => {
      if (snapshot.value !== null) isStale.value = true
    },
    close: () => {
      snapshot.value = null
      isStale.value = false
    },
  }
}
