// Runs under real headless Chromium (see test/vitest.browser.config.ts): jsdom
// has no canvas, so only a browser shows what Chart.js makes of a color.
import Chart from 'chart.js/auto'
import { afterEach, beforeEach, expect, test } from 'vitest'
import HtmlRenderer from '../../src/lpm/renderers/html'
import { initialize } from '../../src/scamper'
import { runProgramValues } from '../harness.js'
import '../../src/app/web/renderers'

// https://github.com/slag-plt/scamper/issues/840

const animation = Chart.defaults.animation

beforeEach(async () => {
  await initialize()
  // So that the first frame is the finished plot.
  Chart.defaults.animation = false
})

afterEach(() => {
  Chart.defaults.animation = animation
  document.body.replaceChildren()
})

/** How many pixels of `canvas` are exactly the opaque color `rgb`. */
function count (canvas: HTMLCanvasElement, rgb: [number, number, number]): number {
  const context = canvas.getContext('2d')
  if (context === null) throw new Error('the plot has no 2d context')
  const { data } = context.getImageData(0, 0, canvas.width, canvas.height)
  let n = 0
  for (let i = 0; i < data.length; i += 4) {
    if (rgb.every((c, j) => data[i + j] === c) && data[i + 3] === 255) n++
  }
  return n
}

test('#840: each bar is drawn in the rgb or hsv it was given', async () => {
  const [plot] = await runProgramValues(`
    (import data)
    (import image)
    (plot-category (list "a" "b")
      (with-dataset-options
        (list (pair "background-color" (vector (rgb 255 0 0) (hsv 240 100 100))))
        (dataset-bar "t" (list 1 1))))
  `)
  const canvas = HtmlRenderer.render(plot) as HTMLCanvasElement
  document.body.append(canvas)

  await expect.poll(() => count(canvas, [255, 0, 0])).toBeGreaterThan(1000)
  expect(count(canvas, [0, 0, 255])).toBeGreaterThan(1000)
})
