import { ref, shallowRef, type Ref, type ShallowRef } from 'vue'
import type { Range, Value } from '../../../lpm'
import Scamper from '../../../scamper'
import type { ProgramRenderers } from '../../../lpm/program-renderers'
import { compileRecording } from '../../../scheme'
import {
  classifyRecordingRun,
  type RecordedRow,
  type RecordingEnd,
} from '../../../scheme/recorder'

/** How long a recording may run before it is stopped. */
export const VALUES_LIMIT_MS = 2000

/** The most rows the panel draws. */
export const MAX_SHOWN_ROWS = 50

/** The values an expression took, or why there are none to show. */
export type ValuesSnapshot =
  | { kind: 'message'; message: string }
  | {
      kind: 'values'
      /** The expression's own source text, and where it is. */
      expression: string
      range: Range
      /** The function's `@example` calls, and which of them was run. */
      examples: string[]
      example: number
      params: string[]
      rows: RecordedRow[]
      /** Whether the run got as far as the example, or the expression. */
      started: boolean
      /** Why the run ended, or null while it is still going. */
      end: RecordingEnd | null
      /** The renderers that the run set, if any. */
      program?: ProgramRenderers
    }

/** @returns the source in `range`, moved left as a block to where it starts. */
export function sourceAt(src: string, range: Range): string {
  const begin = range.begin.idx
  const column = begin - (src.lastIndexOf('\n', begin - 1) + 1)
  return src
    .slice(begin, range.end.idx + 1)
    .replaceAll(`\n${' '.repeat(column)}`, '\n')
}

/** One line of the panel's table. */
export interface ShownRow {
  cells: Value[]
  /** How far to indent the row; always 0 for a recursion that never branches. */
  depth: number
  finished: boolean
  value?: Value
}

/**
 * Lays recorded rows out as a table: a column per parameter, less one that
 * would only repeat the value. Rows with nothing else to tell them apart are
 * numbered.
 */
export function tableOf(
  rows: RecordedRow[],
  params: string[],
  expression: string,
): { columns: string[]; rows: ShownRow[] } {
  const children = new Map<number, number>()
  const depths: number[] = []
  // A call is recorded before any it makes, so a parent's depth is known.
  for (const { parent } of rows) {
    depths.push(parent === undefined ? 0 : depths[parent] + 1)
    if (parent !== undefined) children.set(parent, (children.get(parent) ?? 0) + 1)
  }
  const branches = [...children.values()].some((n) => n > 1)
  const kept = params.flatMap((p, i) => (p === expression ? [] : [i]))
  const numbered = kept.length === 0 && rows.length > 1
  return {
    columns: numbered ? ['call'] : kept.map((i) => params[i]),
    rows: rows.slice(0, MAX_SHOWN_ROWS).map((r, n) => ({
      cells: numbered ? [n + 1] : kept.map((i) => r.args[i]),
      depth: branches ? depths[n] : 0,
      finished: r.finished,
      value: r.value,
    })),
  }
}

export interface Values {
  /** What is on show, or null while the panel is closed. */
  readonly snapshot: Readonly<ShallowRef<ValuesSnapshot | null>>
  /** True once the file has been edited since the values were recorded. */
  readonly isStale: Readonly<Ref<boolean>>
  /**
   * Records the values of the smallest expression in `src` covering `range`,
   * in place of whatever was on show.
   * @param folder the folder that the program is in
   */
  take: (src: string, range: Range, folder: string) => Promise<void>
  /** Records the same expression again, in another of its examples. */
  chooseExample: (example: number) => Promise<void>
  /** Notes that the file changed under the values on show. */
  noteEdit: () => void
  close: () => void
}

/**
 * The Values panel's state: every value one expression took, recorded when
 * asked for and kept until the next request. Like the syntax tree, an edit
 * marks it stale rather than changing it under someone reading it.
 */
export function useValues(limitMs = VALUES_LIMIT_MS): Values {
  const snapshot = shallowRef<ValuesSnapshot | null>(null)
  const isStale = ref(false)
  let asked: { src: string; range: Range; folder: string } | null = null
  let abandon: () => void = () => undefined

  async function record(example: number): Promise<void> {
    if (asked === null) return
    abandon()
    const { src, range, folder } = asked
    const { recording, diagnostics } = compileRecording(src, range, example, folder)
    if (recording === undefined) {
      snapshot.value = {
        kind: 'message',
        message: diagnostics.at(0)?.message ?? 'This has no values to show.',
      }
      return
    }
    const { prog, recorder, params, examples } = recording
    const show = (end: RecordingEnd | null, program?: ProgramRenderers) => {
      snapshot.value = {
        kind: 'values',
        expression: sourceAt(src, recording.range),
        range: recording.range,
        examples,
        example,
        params,
        rows: recorder.rows(),
        started: recorder.started,
        end,
        program,
      }
    }
    show(null)
    const run = Scamper.getInstance().runAside(prog, limitMs, folder)
    abandon = run.cancel
    // Never settles once abandoned, so an old recording cannot replace a newer.
    show(classifyRecordingRun(recorder, await run.done), run.renderers())
  }

  return {
    snapshot,
    isStale,
    take: (src, range, folder) => {
      asked = { src, range, folder }
      isStale.value = false
      return record(0)
    },
    chooseExample: record,
    noteEdit: () => {
      if (snapshot.value !== null) isStale.value = true
    },
    close: () => {
      abandon()
      asked = null
      snapshot.value = null
      isStale.value = false
    },
  }
}
