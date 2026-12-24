import * as L from '../../../lpm'
import HTMLRenderer from '../../../lpm/renderers/html.js'
import { Plot, data_plotQ } from '../viz.js'
import { plotConfig } from './config.js'

import Chart from 'chart.js/auto'

HTMLRenderer.registerCustomRenderer(data_plotQ, (v: L.Value): HTMLElement => {
  const canvas = document.createElement('canvas')
  canvas.width = 800
  canvas.ariaLabel = 'Plot'
  canvas.role = 'img'
  canvas.innerText = 'Plot'
  new Chart(canvas, plotConfig(v as Plot))
  return canvas
})
