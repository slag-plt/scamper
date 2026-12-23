import { structKind, Value } from '../lang.js'
import * as R from './index.js'
import * as U from '../util.js'

/** What stands for a value found inside itself, which no code writes. */
export const CIRCULAR = '[circular]'

/** Renders a value as the Scamper code that writes it. */
export class Renderer extends R.Renderer<string> {
  /**
   * @param col the column this rendering starts at, so a custom renderer that
   *   breaks lines can indent the continuation ones to sit under it. Callers
   *   writing a prefix first -- the trace's "--> ", say -- pass its width.
   */
  public render(v: Value, col = 0): string {
    const enclosing = new Set<Value>()
    // N.B., a nested value comes back through `write`, so that a custom
    // renderer also claims one inside an aggregate.
    const write = (x: Value, col = 0): string => {
      const customRenderer = this.getCustomRendererFor(x)
      return customRenderer
        ? customRenderer(x, col)
        : this.renderCode(x, enclosing, write)
    }
    return write(v, col)
  }

  /**
   * Renders `v` by the rules that every textual renderer shares.
   *
   * @param enclosing the values that `v` is inside. One found there again is
   *   written as `CIRCULAR`, since writing it out would never end (#812).
   * @param render how to render a value nested inside `v`.
   */
  protected renderCode(
    v: Value,
    enclosing: Set<Value>,
    render: (v: Value) => string,
  ): string {
    if (enclosing.has(v)) return CIRCULAR
    enclosing.add(v)
    const text = this.renderShape(v, render)
    enclosing.delete(v)
    return text
  }

  /** The rules themselves, so that no two can drift (#545): one per value shape. */
  private renderShape(v: Value, render: (v: Value) => string): string {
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
          return `[Blob: ${JSON.stringify(v)}]`
        }
    }
  }
}

const TextRenderer = new Renderer()
export default TextRenderer
