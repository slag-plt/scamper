import * as L from '../../../lpm'
import HtmlRenderer from '../../../lpm/renderers/html.js'
import type { RenderOptions } from '../../../lpm/renderers/index.js'
import TextRenderer from '../../../lpm/renderers/text.js'
import { Rgb, Hsv, color_isRgb, color_isHsv } from '../color.js'
import { swatchStyle } from './swatch.js'
import { Drawing, drawing_drawingQ, drawing_renderer } from '../drawing.js'
import { ReactiveImageFile, image_isReactiveImageFile } from '../image.js'
import { imageToScene, loadImage } from '../decode.js'

/***** Colors ******************************************************************/

/** A color as a small square of it; see `ColorSwatch.vue`, its Vue twin. */
function renderSwatch (v: L.Value): HTMLElement {
  const color = v as Rgb | Hsv
  const label = TextRenderer.render(color)
  const ret = document.createElement('span')
  ret.className = 'color'
  ret.setAttribute('role', 'img')
  ret.setAttribute('aria-label', label)
  ret.title = label
  const square = document.createElement('span')
  Object.assign(square.style, swatchStyle(color))
  ret.appendChild(square)
  return ret
}

HtmlRenderer.registerCustomRenderer(color_isRgb, renderSwatch)
HtmlRenderer.registerCustomRenderer(color_isHsv, renderSwatch)

/***** Drawings ****************************************************************/

HtmlRenderer.registerCustomRenderer(drawing_drawingQ, (v: L.Value) => drawing_renderer(v as Drawing))

/***** Reactive image files *****************************************************/

function render (rif: ReactiveImageFile, options: RenderOptions): HTMLElement {
  // The run comes from the value. Rendering looks like it happens during a
  // step, but the scheduler clears `steppingTaskId` before emitting output, so
  // resolving one here finds the foreground run -- and a reading page has none
  // (#397).
  const ret = document.createElement('div')
  const inp = document.createElement('input')
  const outp = document.createElement('div')

  inp.type = 'file'
  inp.accept = 'image/*'
  inp.addEventListener('change', () => {
    if (inp.files === null || inp.files.length === 0) { return }
    outp.innerText = 'Loading...'
    // An object URL rather than FileReader's data URL: no base64 copy of the
    // whole image, and the same route image-load takes. Revoked on both paths
    // -- the image has finished decoding by the time its load resolves.
    const url = URL.createObjectURL(inp.files[0])
    loadImage(url, 'Could not read that file as an image')
      .then((img) => {
        // Run the callback as a fiber (JS can no longer call the closure) and
        // render its result; a callback error surfaces in the output pane.
        rif[L.runField].spawn(rif.callback, [imageToScene(img)], (r) => {
          outp.innerHTML = ''
          if (r !== null) {
            const program = options.program?.forAnother()
            outp.appendChild(HtmlRenderer.render(r, { ...options, program }))
          }
        })
      })
      // Said out loud rather than leaving "Loading..." on screen forever, which
      // is what a file the browser cannot decode used to do.
      .catch((e: unknown) => {
        outp.innerText = e instanceof Error ? e.message : String(e)
      })
      .finally(() => { URL.revokeObjectURL(url) })
  }, false)

  ret.appendChild(inp)
  ret.appendChild(document.createElement('br'))
  ret.appendChild(outp)
  return ret
}

HtmlRenderer.registerCustomRenderer(
  image_isReactiveImageFile,
  (v, _render, options) => render(v as ReactiveImageFile, options),
  'default',
  'text',
)
