<script setup lang="ts">
import { computed, inject, provide, type PropType } from 'vue'
import type { Value } from '../../lpm/lang'
import type { ProgramRenderers } from '../../lpm/program-renderers'
import { drawsNothing } from '../../lpm/renderers'
import VueRenderer from '../../lpm/renderers/vue'
import CodeElement from '../../lpm/renderers/vue/components/CodeElement.vue'
import { NestingKey } from '../../lpm/renderers/vue/nesting'
import { RenderOptionsKey } from '../../lpm/renderers/vue/render-options'
import ValueRenderer from '../../lpm/renderers/vue/ValueRenderer.vue'
import { currentTheme } from '../../theme'
import { tok } from '../ast'
import { renderToParts } from '../pretty'
import { textLeaf, valueToLayout, type LeafLayout } from '../value-layout'
import { ColumnsKey } from './columns'

/**
 * Draws a value that a program printed, as ValueRenderer does, but laid out as
 * code is: one too wide for the window is broken over several lines (#457).
 */
const props = defineProps({
  // As in ValueRenderer.vue, so that Vue casts nothing (#444).
  value: { type: null as unknown as PropType<Value>, required: true },
  /** The renderers of the program that printed the value, if it has any. */
  program: { type: Object as PropType<ProgramRenderers>, default: undefined },
})

const given = inject(RenderOptionsKey, null)
const options = computed(() => ({
  ...given?.value,
  program: props.program?.restart(currentTheme.value),
}))
provide(RenderOptionsKey, options)
provide(NestingKey, {
  depth: 0,
  loopFree: computed(() => true),
  isWithin: () => false,
  hasAsked: true,
})

/** What is drawn counts as one column: its real width is not known. */
const leaf: LeafLayout = (v, write, options) => {
  const { category } = options
  const isText = category === 'text'
  if (drawsNothing(v)) return tok('')
  if (
    VueRenderer.getCustomRendererFor(v, category) !== null ||
    (!isText && VueRenderer.getCustomRendererFor(v) !== null) ||
    VueRenderer.getStrategy(v)?.type === 'dom' ||
    v instanceof Error
  ) {
    return { kind: 'val', value: v, columns: 1 }
  }
  const words = VueRenderer.textOf(v)
  if (words !== undefined) return tok(words)
  return isText ? textLeaf(v, write, options) : undefined
}

const layout = computed(() =>
  valueToLayout(props.value, options.value, VueRenderer, leaf),
)
const columns = inject(ColumnsKey, undefined)
const parts = computed(() => renderToParts(layout.value, columns?.value, 'value'))
</script>

<template>
  <template v-for="(part, i) in parts" :key="i">
    <CodeElement v-if="typeof part === 'string'" class="run">{{ part }}</CodeElement>
    <ValueRenderer v-else :value="part.value" />
  </template>
</template>

<style scoped>
/* The line breaks and the indentation are in the text itself. */
.run {
  white-space: pre-wrap;
}
</style>
