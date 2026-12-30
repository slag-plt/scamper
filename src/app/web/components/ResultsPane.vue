<script setup lang="ts">
import { computed, provide, shallowRef } from 'vue'
import ResultsToolbar from './ResultsToolbar.vue'
import OutputPane from './OutputPane.vue'
import type { OutputPaneType } from '../composables/use-output-pane'
import { ErrorLocatorKey } from '../../../lpm/renderers/vue/error-locator'
import type { Range } from '../../../lpm'

const props = defineProps<{
  isDirty: boolean
}>()

const emit = defineEmits<{
  /** An error is being pointed at, about this code; null once it no longer is. */
  markError: [range: Range | null]
  /** An error was clicked, about this code. */
  goToError: [range: Range]
}>()

provide(ErrorLocatorKey, {
  isCurrent: computed(() => !props.isDirty),
  mark: (range) => { emit('markError', range) },
  goTo: (range) => { emit('goToError', range) },
})

const outputPaneRef = shallowRef<OutputPaneType | null>(null)

const display = computed(() => outputPaneRef.value?.display)

defineExpose({
  reset: (options?: { keepsPlace?: boolean }) => outputPaneRef.value?.reset(options),
  settle: () => outputPaneRef.value?.settle(),
  scrollToBottom: () => outputPaneRef.value?.scrollToBottom(),
  display,
})
</script>

<template>
  <ResultsToolbar :is-dirty="isDirty" />
  <div class="output-container">
    <OutputPane ref="outputPaneRef" />
  </div>
</template>

<style scoped>
.output-container {
  flex: 1;
  min-height: 0;
  background: var(--surface);
  color: var(--fg);
}
</style>
