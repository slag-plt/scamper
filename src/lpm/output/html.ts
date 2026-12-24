import * as LPM from '..'
import type { ProgramRenderers } from '../program-renderers.js'
import HtmlRenderer from '../renderers/html.js'
import { drawsNothing, RenderOptions } from '../renderers/index.js'
import { OutputChannel, ErrorChannel } from './channel.js'

// import hljs from 'highlight.js'

// export function mkCodeElement (text: string): HTMLElement {
//   const elt = hljs.highlight(text, {language: 'scheme', ignoreIllegals: true})
//   const ret = document.createElement('code')
//   ret.classList.add('hljs')
//   ret.innerHTML = elt.value
//   ret.tabIndex = 0;
//   return ret
// }

// export function mkSourceBlock (text: string): HTMLElement {
//   const elt = hljs.highlight(text, {language: 'scheme', ignoreIllegals: true})
//   const ret = document.createElement('pre')
//   ret.classList.add('hljs')
//   ret.innerHTML = elt.value
//   ret.tabIndex = 0;
//   return ret
// }

export function renderToOutput(
  output: HTMLElement,
  v: LPM.Value,
  options: RenderOptions = {},
) {
  // Nothing to show needs nothing to show it in. `.scamper-output` is a block a
  // page gives spacing to, so wrapping a void would leave an empty gap in the
  // transcript where the word `void` used to be (#635).
  if (drawsNothing(v)) return
  const div = document.createElement('div')
  div.classList.add('scamper-output')
  div.appendChild(HtmlRenderer.render(v, options))
  output.appendChild(div)
}

export class HTMLDisplay implements OutputChannel, ErrorChannel {
  levels: HTMLElement[]
  private _totalSends = 0

  constructor(
    root: HTMLElement,
    private readonly options: RenderOptions = {},
  ) {
    this.levels = [root]
  }

  send(v: LPM.Value, program?: ProgramRenderers): void {
    renderToOutput(this.levels[this.levels.length - 1], v, {
      ...this.options,
      program,
    })
    this._totalSends++
  }

  report(err: LPM.ScamperError): void {
    renderToOutput(this.levels[this.levels.length - 1], err)
  }

  pushLevel(...attrs: string[]) {
    const elt = document.createElement('div')
    // HACK: if we're pushing a trace block, infuse it with an onclick to
    // collapse its enclosing trace-block, if it has one.
    if (attrs.includes('trace')) {
      elt.addEventListener('click', (_e) => {
        for (const child of elt.children) {
          if (
            // eslint-disable-next-line no-restricted-syntax -- a click listener on an element this class made with document.createElement, so a DOM is the precondition for the line running at all; a guard would be dead code.
            child instanceof HTMLElement &&
            child.classList.contains('trace-block')
          ) {
            child.classList.toggle('collapsed')
          }
        }
      })
    }
    elt.classList.add(...attrs)
    this.levels[this.levels.length - 1].appendChild(elt)
    this.levels.push(elt)
  }

  popLevel() {
    if (this.levels.length === 1) {
      throw new Error('Cannot pop the root level')
    }
    this.levels.pop()
  }

  get totalSends() {
    return this._totalSends
  }
}

export function isHTMLDisplay(out: OutputChannel): out is HTMLDisplay {
  return out instanceof HTMLDisplay
}

export default HTMLDisplay
