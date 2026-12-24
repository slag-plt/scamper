import { structKind, List, Value } from '../lang.js'
import { ICE, ScamperError } from '../error.js'
import * as R from './index.js'
import * as U from '../util.js'
import { breakLoops, CIRCULAR } from './loops.js'
import TextRenderer from './text.js'

export function mkCodeElement(text: string): HTMLElement {
  const ret = document.createElement('code')
  ret.textContent = text
  ret.tabIndex = 0
  return ret
}

/**
 * How a void value is drawn: an element that takes up no space at all. A
 * statement producing void keeps its place in the output -- so nothing that
 * counts output blocks shifts -- while showing the reader nothing (#596).
 */
export function mkHiddenElement(): HTMLElement {
  const ret = document.createElement('div')
  ret.style.display = 'none'
  return ret
}

export class Renderer extends R.Renderer<HTMLElement> {
  render(v: Value, options: R.RenderOptions = {}): HTMLElement {
    const { category = 'default' } = options
    const draw: (x: Value) => HTMLElement = breakLoops(
      (x) => {
        const chosen =
          category === 'default' ? null : this.getCustomRendererFor(x, category)
        return chosen?.(x, draw, options) ?? this.renderShape(x, draw, options)
      },
      () => mkCodeElement(CIRCULAR),
    )
    return draw(v)
  }

  /** @param render how to render a value nested inside `v`. */
  private renderShape(
    v: Value,
    render: (v: Value) => HTMLElement,
    options: R.RenderOptions,
  ): HTMLElement {
    switch (typeof v) {
      case 'boolean':
        return mkCodeElement(v ? '#t' : '#f')
      case 'number':
        return mkCodeElement(v.toString())
      case 'string':
        return mkCodeElement(`"${U.escapeStringLiteral(v)}"`)
      case 'undefined':
        return mkHiddenElement()
      default:
        if (v === null) {
          // The empty list is `null`: `docs/DIFFERENCES.md` states it outright,
          // "not `'()`" -- necessarily, since Scamper has no quotation. #612
          // aligned the editor and the CLI on that spelling and missed this
          // renderer, which is the one behind an embedded reading (#668).
          return mkCodeElement('null')
        } else if (U.isArray(v)) {
          if (v.length === 0) {
            return mkCodeElement('(vector)')
          }
          const ret = mkCodeElement('(vector ')
          ret.appendChild(render(v[0]))
          v.slice(1).forEach((e) => {
            ret.appendChild(mkCodeElement(' '))
            ret.appendChild(render(e))
          })
          ret.append(mkCodeElement(')'))
          return ret
        } else if (U.isClosure(v)) {
          // TODO: should really make this more readable
          return mkCodeElement('[Function (closure)]')
        } else if (U.isJsFunction(v)) {
          return mkCodeElement(`[Function (${v.name || '##anonymous##'})]`)
        } else if (U.isChar(v)) {
          return mkCodeElement(`#\\${U.charToName(v.value)}`)
        } else if (U.isList(v)) {
          const ret = mkCodeElement('(list ')
          let cur: List = v
          // N.B., we know the list is non-empty because we cover the null case already
          ret.appendChild(render(cur.head))
          cur = cur.tail
          while (cur !== null) {
            ret.appendChild(mkCodeElement(' '))
            ret.appendChild(render(cur.head))
            cur = cur.tail
          }
          ret.append(mkCodeElement(')'))
          return ret
        } else if (U.isPair(v)) {
          // TODO: do we introduce `( . `)` for pairs again?
          const ret = mkCodeElement('(pair ')
          ret.appendChild(render(v.fst))
          ret.appendChild(mkCodeElement(' '))
          ret.appendChild(render(v.snd))
          ret.append(mkCodeElement(')'))
          return ret
        } else if (
          // eslint-disable-next-line no-restricted-syntax -- this is the browser's renderer: every other branch calls document.createElement, so a guard would only move the ReferenceError one branch along.
          v instanceof HTMLElement
        ) {
          return v
        } else {
          // TODO: note: we never cycle back to expToHTML if the value is an
          // embedded expression. This shouldn't happy for now, so we'll
          // defer fixing this bug until we refactor our AST to be more concise.
          const customRenderer = this.getCustomRendererFor(v)
          if (customRenderer !== null) {
            return options.category === 'text'
              ? mkCodeElement(TextRenderer.render(v, options))
              : customRenderer(v, render, options)
          } else if (U.isStruct(v)) {
            const fields = U.getFieldsOfStruct(v)
            if (fields.length === 0) {
              return mkCodeElement(`(${v[structKind]})`)
            } else {
              const ret = mkCodeElement(`(${v[structKind]} `)
              ret.appendChild(render(v[fields[0]]))
              for (let i = 1; i < fields.length; i++) {
                ret.appendChild(mkCodeElement(' '))
                ret.appendChild(render(v[fields[i]]))
              }
              ret.append(mkCodeElement(')'))
              return ret
            }
          } else if (v instanceof ScamperError) {
            return mkCodeElement(v.toString())
          } else if (v instanceof ICE) {
            return mkCodeElement(v.toString())
          } else if (v instanceof Error) {
            return mkCodeElement(v.toString())
          } else if (U.isObj(v)) {
            // {"k1" v1 "k2" v2} -- the literal a student writes (#751). The
            // values are rendered as elements so a map holding an image or a
            // list renders those properly.
            const keys = Object.keys(v)
            if (keys.length === 0) {
              return mkCodeElement('{}')
            }
            const ret = mkCodeElement('{')
            keys.forEach((k, i) => {
              ret.appendChild(
                mkCodeElement(
                  `${i > 0 ? ' ' : ''}"${U.escapeStringLiteral(k)}" `,
                ),
              )
              ret.appendChild(render(v[k]))
            })
            ret.append(mkCodeElement('}'))
            return ret
          } else {
            return mkCodeElement(`[Blob: ${JSON.stringify(v)}]`)
          }
        }
    }
  }
}

const HTMLRenderer = new Renderer()
export default HTMLRenderer
