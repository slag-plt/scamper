import { ref, shallowRef, type Ref, type ShallowRef } from 'vue'
import {
  buildAstTree,
  describeAstTree,
  type AstTreeNode,
} from '../../../scheme/ast-tree'
import type { ScamperDiagnostic } from '../../../scheme/diagnostic'
import { parseProgramFromSource } from '../../../scheme/lezer-bridge'

/** What the syntax tree panel shows of a program. */
export interface AstSnapshot {
  nodes: AstTreeNode[]
  description: string
  /** The first reason the program does not parse, if that is so. */
  error?: string
}

/** The syntax tree of `src`, which is a best guess if it does not parse. */
export function snapshotOf(src: string): AstSnapshot {
  const diagnostics: ScamperDiagnostic[] = []
  const nodes = buildAstTree(parseProgramFromSource(diagnostics, src), src)
  return {
    nodes,
    description: describeAstTree(nodes),
    error: diagnostics.map(describeError).at(0),
  }
}

/** The message of `d` and where it is, worded as the output pane words it. */
function describeError({ message, range }: ScamperDiagnostic): string {
  if (range === undefined || range.begin.line < 0) return message
  const { line, col } = range.begin
  return `${message} (line ${String(line)}, column ${String(col)})`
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
