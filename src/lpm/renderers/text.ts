import { structKind, Value } from '../lang.js'
import * as R from './index.js'
import * as U from '../util.js'
import type { Shown } from '../program-renderers.js'
import { mkDraw } from './loops.js'

/** Renders a value as the Scamper code that writes it. */
export class Renderer extends R.Renderer<string> {
  public render(v: Value, options: R.RenderOptions = {}): string {
    return this.renderUpTo(Infinity, v, options)
  }

  /** Renders `v`, cut short if it is longer than `maxLength` characters. */
  public renderUpTo(
    maxLength: number,
    v: Value,
    options: R.RenderOptions = {},
  ): string {
    // The characters that there is still room for. Leaving out what comes after
    // them keeps a long value cheap, and a deep one from overflowing the stack.
    let left = maxLength
    // N.B., a nested value comes back through `write`, so that a custom
    // renderer also claims one inside an aggregate.
    const write = (x: Value): string => {
      if (left <= 0) return ''
      const before = left
      // What a value takes before the ones inside it, at the very least: `(s `.
      left -= 3
      // Before it is escaped, which would take long for a long string.
      const text = draw(typeof x === 'string' ? x.slice(0, before) : x)
      left = before - text.length
      return text
    }
    const draw = mkDraw<string>(
      (x) => this.replace(x, options),
      (x) => {
        const custom =
          this.getChosenRendererFor(x, options) ?? this.getCustomRendererFor(x)
        return custom?.(x, write, options) ?? this.renderCode(x, write)
      },
      (words) => words,
    )
    const text = write(v)
    return text.length > maxLength ? `${text.slice(0, maxLength)}…` : text
  }

  /** As `replace` for any other, but for where only text can be shown. */
  public override replace(
    v: Value,
    { category, program }: R.RenderOptions,
  ): Shown | undefined {
    const debug = category === 'debug' ? program?.show(v, 'debug') : undefined
    return debug ?? super.replace(v, { category: 'text', program })
  }

  /**
   * Renders `v` by the rules that every textual renderer shares, so that no two
   * can drift (#545): one per value shape.
   *
   * @param render how to render a value nested inside `v`.
   */
  protected renderCode(v: Value, render: (v: Value) => string): string {
    switch (typeof v) {
      case 'boolean':
        return v ? '#t' : '#f'
      case 'number':
        return v.toString()
      case 'string':
        return `"${U.escapeStringLiteral(v)}"`
      case 'undefined':
        return 'void'
      default:
        if (v === null) {
          return 'null'
        } else if (U.isArray(v)) {
          return v.length === 0
            ? '(vector)'
            : `(vector ${v.map((x) => render(x)).join(' ')})`
        } else if (U.isClosure(v)) {
          return `[Function: ${v.name ?? '##anonymous##'}]`
        } else if (U.isFunction(v)) {
          return `[Function: ${v.name ?? '##anonymous##'}]`
        } else if (U.isChar(v)) {
          return `#\\${U.charToName(v.value)}`
        } else if (U.isList(v)) {
          return `(list ${U.listToVector(v).map((x) => render(x)).join(' ')})`
        } else if (U.isPair(v)) {
          return `(pair ${render(v.fst)} ${render(v.snd)})`
        } else if (typeof HTMLElement !== 'undefined' && v instanceof HTMLElement) {
          // N.B., the `typeof` guard is what lets this answer "no" outside the
          // browser, where the global is undeclared rather than merely undefined.
          return '[HTMLElement]'
        } else if (U.isStruct(v)) {
          const fields = U.getFieldsOfStruct(v).map((f) => ` ${render(v[f])}`)
          return `(${v[structKind]}${fields.join('')})`
        } else if (v instanceof Error) {
          return v.toString()
        } else if (U.isObj(v)) {
          // The literal a student writes, so what Scamper prints reads back as
          // the same map (#751), so far as its values do.
          const entries = Object.keys(v).map(
            (k) => `"${U.escapeStringLiteral(k)}" ${render(v[k])}`,
          )
          return `{${entries.join(' ')}}`
        } else {
          return this.renderObject(v)
        }
    }
  }

  /** Renders a Javascript object that no Scamper code writes. */
  protected renderObject(v: object): string {
    return `[Blob: ${JSON.stringify(v)}]`
  }
}

const TextRenderer = new Renderer()
export default TextRenderer
