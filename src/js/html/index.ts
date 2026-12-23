import * as L from '../../lpm'
import MessageRenderer from '../../lpm/renderers/message.js'
import { requireBrowser } from '../browser.js'

export function html_isElement(v: L.Value): boolean {
  return typeof HTMLElement !== 'undefined' && v instanceof HTMLElement
}

export function html_textAreaQ(v: L.Value): boolean {
  return typeof HTMLTextAreaElement !== 'undefined' && v instanceof HTMLTextAreaElement
}

export function html_buttonQ(v: L.Value): boolean {
  return typeof HTMLButtonElement !== 'undefined' && v instanceof HTMLButtonElement
}

export function html_textArea(id: string): HTMLTextAreaElement {
  requireBrowser()
  const ret = document.createElement('textarea')
  ret.id = id
  return ret
}

export function html_textAreaGet(textArea: HTMLTextAreaElement): string {
  return textArea.textContent
}

export function html_button(label: string, fn: L.ScamperFn): HTMLButtonElement {
  requireBrowser()
  const ret = document.createElement('button')
  ret.textContent = label
  // Each click runs the (zero-argument) callback as a fresh fiber; a JS handler
  // can no longer call the closure directly. Errors surface in the output pane.
  // The run's AbortSignal removes the listener when the program is re-run/stopped.
  const run = L.currentRun()
  ret.addEventListener('click', () => { run.spawn(fn, []) }, {
    signal: run.signal,
  })
  return ret
}

export function html_tag(name: string, ...children: L.Value[]): HTMLElement {
  requireBrowser()
  const elt = document.createElement(name)
  if (children.length > 0 && L.isList(children[0])) {
    const attrs = L.listToVector(children[0])
    for (const attr of attrs) {
      if (L.isPair(attr)) {
        const pair = attr
        if (!L.isString(pair.fst)) {
          throw new L.ScamperError('Runtime', `attribute must be a string: ${MessageRenderer.render(pair.fst)}`)
        } else if (!L.isString(pair.snd)) {
          throw new L.ScamperError('Runtime', `attribute value must be a string: ${MessageRenderer.render(pair.snd)}`)
        } else {
          elt.setAttribute(pair.fst, pair.snd)
        }
      }
    }
    // N.B., drop the attribute list, leaving the children behind
    children = children.slice(1)
  }
  for (const child of children) {
    // eslint-disable-next-line no-restricted-syntax -- html_tag calls requireBrowser() first, so there is no DOM-free path here; a guard would quietly send every child down the textContent branch instead.
    if (child instanceof HTMLElement) {
      elt.appendChild(child)
    } else {
      elt.textContent = child as string
    }
  }
  return elt
}

export function html_tagSetChildren(elt: HTMLElement, ...children: L.Value[]) {
  requireBrowser()
  // eslint-disable-next-line no-restricted-syntax -- requireBrowser() ran on the line above, and guarding a negated test honestly needs `typeof HTMLElement === 'undefined' || ...`, whose reading is "on the CLI, reject every argument" -- requireBrowser's message, badly spelled.
  if (!(elt instanceof HTMLElement)) {
    throw new L.ScamperError('Runtime', `expected an HTML element as the first argument, received ${MessageRenderer.render(elt)}`)
  } else {
    children.forEach((e, i) => {
      // eslint-disable-next-line no-restricted-syntax -- as above: requireBrowser() covers it, and guarding a negated test would only restate its message.
      if (!(e instanceof HTMLElement)) {
        throw new L.ScamperError('Runtime', `expected an HTML element as the ${L.ordinal(i)} child, received ${MessageRenderer.render(e)}`)
      }
    })
    // N.B., clear the current set of children
    elt.replaceChildren(children as unknown as Node)
    elt.textContent = ''
    for (const child of children) {
      elt.appendChild(child as HTMLElement)
    }
  }
}

export function html_onKeydown(fn: L.ScamperFn): void {
  requireBrowser()
  // Each keydown runs `(fn key)` as a fresh fiber; errors surface in the output
  // pane rather than an alert. The run's AbortSignal removes the listener when
  // the program is re-run/stopped.
  const run = L.currentRun()
  window.addEventListener('keydown', (e) => { run.spawn(fn, [e.key]) }, {
    signal: run.signal,
  })
}
