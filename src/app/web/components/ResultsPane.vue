<script setup lang="ts">
import { computed, provide, shallowRef } from 'vue'
import ResultsToolbar from './ResultsToolbar.vue'
import OutputPane from './OutputPane.vue'
import type { OutputPaneType } from '../composables/use-output-pane'
import { ErrorLocatorKey } from '../../../lpm/renderers/vue/error-locator'
import type { CompileFailure } from '../composables/use-scamper-session'
import type { Range } from '../../../lpm'

const props = defineProps<{
  /** Whether the code has changed since it was last run, or found not to compile. */
  isDirty: boolean
  /** Whether it is about to run by itself. */
  isRunComing?: boolean
  /** Set while the code does not compile. */
  failure?: CompileFailure | null
  /** Whether nothing else on the page names this pane. */
  hasTitle?: boolean
}>()

const emit = defineEmits<{
  /** An error is being pointed at, about this code; null once it no longer is. */
  markError: [range: Range | null]
  /** An error was clicked, about this code. */
  goToError: [range: Range]
}>()

provide(ErrorLocatorKey, {
  isCurrent: computed(() => !props.isDirty && !props.failure),
  mark: (range) => { emit('markError', range) },
  goTo: (range) => { emit('goToError', range) },
})

const outputPaneRef = shallowRef<OutputPaneType | null>(null)

const display = computed(() => outputPaneRef.value?.display)
const results = computed(() => outputPaneRef.value?.results)

/**
 * What to say of an output that is not of the code as it is now. Someone who is typing is
 * not told that it has yet to compile, as the Code Problems pane is there for that.
 */
const note = computed(() => {
  if (props.failure) {
    return props.failure.isAsked && props.failure.hasRun ? 'Last working run' : undefined
  }
  return props.isDirty && !props.isRunComing
    ? 'Your code has changed since this run' : undefined
})

const emptyText = computed(() =>
  props.failure && !props.failure.hasRun
    ? 'Nothing ran, because the code has problems.' : '(Program output)')

defineExpose({
  reset: (options?: { keepsPlace?: boolean }) => outputPaneRef.value?.reset(options),
  settle: () => outputPaneRef.value?.settle(),
  scrollToBottom: () => outputPaneRef.value?.scrollToBottom(),
  display,
  results,
})
</script>

<template>
  <ResultsToolbar
    :has-title="hasTitle"
    :note="note"
    :errors="results?.errors"
    @go-to-error="outputPaneRef?.goToFirstError()"
  />
  <div class="output-container">
    <OutputPane ref="outputPaneRef" :empty-text="emptyText" />
  </div>
</template>

<style scoped>
.output-container {
  position: relative;
  flex: 1;
  min-height: 0;
  background: var(--surface);
  color: var(--fg);
}
</style>
