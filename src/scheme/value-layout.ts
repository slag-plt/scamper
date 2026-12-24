import { structKind, type Value } from '../lpm/lang.js'
import { mkDraw } from '../lpm/renderers/loops.js'
import type { Renderer, RenderOptions } from '../lpm/renderers/index.js'
import TextRenderer from '../lpm/renderers/text.js'
import * as U from '../lpm/util.js'
import {
  braces,
  layoutToFlatString,
  layoutToString,
  parens,
  tok,
  unit,
  val,
  type Layout,
} from './ast.js'
import { PRINT_WIDTH } from './style.js'

/**
 * Values as layouts, so that one too wide for a line is broken over several by
 * the rules for code (#457; see docs/formatting.md).
 */

/** How deep a value is laid out. What is further in is written on one line. */
const MAX_DEPTH = 100

/**
 * Lays out a value that is not simply written as the code for it.
 *
 * @param write writes a value inside it on one line.
 * @returns undefined if `v` is written as code after all.
 */
export type LeafLayout = (
  v: Value,
  write: (v: Value) => string,
  options: RenderOptions,
) => Layout | undefined

type Group = Layout & { kind: 'group' }

/** A form such as `(list 1 2 3)`. */
const form = (name: string, args: Layout[]): Group =>
  parens([tok(name), ...args])

/**
 * A form with any number of items. Simple ones go as many to a line as fit, but
 * how many pictures do is for the browser to say.
 */
function sequence(name: string, items: Layout[]): Layout {
  const isDrawn = (l: Layout) => l.kind === 'val' && l.columns !== undefined
  if (items.some((item) => item.kind === 'group')) return form(name, items)
  return { ...form(name, items), breaks: items.some(isDrawn) ? 'never' : 'fill' }
}

/** @returns the layout of the code that makes `v`, with `draw` for what is in it. */
function codeLayout(v: Value, draw: (v: Value) => Layout): Layout {
  if (v === null) return val(v)
  if (U.isArray(v)) return sequence('vector', v.map((x) => draw(x)))
  if (U.isList(v)) return sequence('list', U.listToVector(v).map((x) => draw(x)))
  if (U.isPair(v)) return form('pair', [draw(v.fst), draw(v.snd)])
  if (U.isStruct(v)) {
    return form(v[structKind], U.getFieldsOfStruct(v).map((f) => draw(v[f])))
  }
  if (U.isObj(v)) {
    return braces(
      Object.keys(v).map((k) =>
        unit([tok(`"${U.escapeStringLiteral(k)}"`), draw(v[k])]),
      ),
    )
  }
  return val(v)
}

/**
 * Lays out a value, which may hold itself (see `mkDraw`).
 *
 * @param renderer asks the program's renderers what they show in place of each
 *   value: once for every place in `v`, in the order that they are read.
 */
export function valueToLayout(
  v: Value,
  options: RenderOptions,
  renderer: Pick<Renderer<unknown>, 'replace'>,
  leaf: LeafLayout,
): Layout {
  const draw: (v: Value, depth: number) => Layout = mkDraw(
    (x, depth) => (depth < MAX_DEPTH ? renderer.replace(x, options) : undefined),
    (x, depth) => {
      if (depth >= MAX_DEPTH) return tok(TextRenderer.render(x, options))
      const inside = (y: Value) => draw(y, depth + 1)
      return (
        leaf(x, (y) => layoutToFlatString(inside(y)), options) ??
        codeLayout(x, inside)
      )
    },
    tok,
  )
  return draw(v, 0)
}

/** Lays out what has a text of its own, such as a recording. */
export const textLeaf: LeafLayout = (v, write, options) => {
  const custom =
    TextRenderer.getCustomRendererFor(v, options.category) ??
    TextRenderer.getCustomRendererFor(v)
  return custom === null ? undefined : tok(custom(v, write, options))
}

/** @returns `v` as text, with line breaks where 80 columns are not enough. */
export function valueToString(v: Value, options: RenderOptions = {}): string {
  const layout = valueToLayout(v, options, TextRenderer, textLeaf)
  return layoutToString(layout, PRINT_WIDTH, 'value')
}
