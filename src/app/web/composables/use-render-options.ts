import { computed, provide } from 'vue'
import { RenderOptionsKey } from '../../../lpm/renderers/vue/render-options'
import { valueCategory } from '../output-prefs'

/** Has the values below this component shown the way the View menu says. */
export function provideRenderOptions(): void {
  provide(
    RenderOptionsKey,
    computed(() => ({ category: valueCategory.value })),
  )
}
