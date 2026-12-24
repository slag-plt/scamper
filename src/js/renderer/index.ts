import * as L from '../../lpm'
import { CATEGORIES, isCategory } from '../../lpm/renderers'
import MessageRenderer from '../../lpm/renderers/message.js'

/**
 * Sets how the running program shows the values that `accepts` returns true
 * for. Renderers are part of its top level, as its definitions are, which only
 * the fiber running it can change (see FiberSignal).
 */
export function renderer_setRenderer(
  accepts: L.Value,
  render: L.Value,
  category = 'default',
): never {
  if (!isCategory(category)) {
    const names = CATEGORIES.map((c) => MessageRenderer.render(c)).join(', ')
    throw new L.ScamperError(
      'Runtime',
      `expects a category that is one of ${names}, but was given ${MessageRenderer.render(category)}`,
    )
  }
  throw new L.FiberSignal((fiber) => {
    fiber.topLevelEnv = fiber.topLevelEnv.extendWithRenderer({ category, accepts, render })
  })
}
