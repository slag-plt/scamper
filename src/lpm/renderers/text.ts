import { structKind, Value } from '../lang.js'
import * as R from './index.js'
import * as U from '../util.js'

/** Renders a value as the Scamper code that writes it. */
export class Renderer extends R.Renderer<string> {
  /**
   * @param col the column this rendering starts at, so a custom renderer that
   *   breaks lines can indent the continuation ones to sit under it. Callers
   *   writing a prefix first -- the trace's "--> ", say -- pass its width.
   */
  public render(v: Value, col = 0): string {
    const customRenderer = this.getCustomRendererFor(v)
    // N.B., the recursion goes back through `render`, so that a custom renderer
    // also claims a value nested inside an aggregate.
    return customRenderer
      ? customRenderer(v, col)
      : this.renderCode(v, (x) => this.render(x))
  }

  /**
   * The rules every textual renderer shares, so that no two can drift (#545):
   * one branch per value shape.
   *
   * @param render how to render a value nested inside an aggregate.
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
          return `[Blob: ${JSON.stringify(v)}]`
        }
    }
  }
}

const TextRenderer = new Renderer()
export default TextRenderer
