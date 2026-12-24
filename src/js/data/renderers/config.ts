import type { ChartConfiguration } from 'chart.js'
import type { Plot } from '../viz.js'

/**
 * @returns the configuration that draws `plot`, which Chart.js may keep: it
 *   writes its own settings into it, and the plot has to stay as it was made.
 */
export function plotConfig ({ opts }: Plot): ChartConfiguration {
  // The options are whatever `with-plot-options` was given, so there is nothing
  // static to check them against; Chart.js validates them itself.
  return {
    ...opts,
    data: { ...(opts.data as object) },
    options: { ...(opts.options as object) },
  } as unknown as ChartConfiguration
}
