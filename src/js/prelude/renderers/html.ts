import * as L from '../../../lpm'
import HTMLRenderer from '../../../lpm/renderers/html.js'
import type { RenderOptions } from '../../../lpm/renderers/index.js'
import { ReactiveFileChooser } from '../files.js'

///// Reactive file chooser ////////////////////////////////////////////////////

function renderReactiveFileChooser (
  v: L.Value,
  _render: unknown,
  options: RenderOptions,
): HTMLElement {
  const rf = v as ReactiveFileChooser
  // Taken from the value rather than resolved here. Rendering looks like it
  // happens during a step, but the scheduler clears `steppingTaskId` before it
  // emits output, so `currentRun()` here falls back to the foreground run --
  // and a reading page has none, so the callback was dropped (#397).
  const ret = document.createElement('div')
  const inp = document.createElement('input')
  const outp = document.createElement('div')
  inp.type = 'file'
  inp.addEventListener('change', () => {
    const reader = new FileReader()
    reader.onload = (e) => {
      if (e.target !== null) {
        outp.innerHTML = ''
        // `readAsText` below, so the result is text rather than bytes.
        const text: string = e.target.result as string
        // Run the callback as a fiber (JS can no longer call the closure) and
        // render its result; a callback error surfaces in the output pane.
        rf[L.runField].spawn(rf.callback, [text], (r) => {
          if (r !== null) {
            const program = options.program?.forAnother()
            outp.appendChild(HTMLRenderer.render(r, { ...options, program }))
          }
        })
      } else {
        outp.innerText = ''
      }
    }
    if (inp.files !== null && inp.files.length > 0) {
      outp.innerText = 'Loading...'
      reader.readAsText(inp.files[0])
    }
  }, false)

  ret.appendChild(inp)
  ret.appendChild(document.createElement('br'))
  ret.appendChild(outp)
  return ret
}

HTMLRenderer.registerCustomRenderer(
  (v) => L.isStructKind(v, 'reactive-file-chooser'), renderReactiveFileChooser,
  'default', 'text')
