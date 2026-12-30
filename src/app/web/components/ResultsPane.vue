<script setup lang="ts">
import { computed, provide, ref, shallowRef, watch } from 'vue'
import CompileProblem from './CompileProblem.vue'
import ResultsToolbar from './ResultsToolbar.vue'
import OutputPane from './OutputPane.vue'
import type { OutputPaneType } from '../composables/use-output-pane'
import { ErrorLocatorKey } from '../../../lpm/renderers/vue/error-locator'
import type { Range, ScamperError } from '../../../lpm'

const props = withDefaults(defineProps<{
  /** Whether the code has changed since it was last run, or found not to compile. */
  isDirty: boolean
  /** Whether it is about to run by itself. */
  isRunComing?: boolean
  /** Why it does not compile, if what is shown is of an earlier program. */
  problems?: readonly ScamperError[]
  /** Whether nothing else on the page names this pane. */
  hasTitle?: boolean
}>(), { problems: () => [] })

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

const isKept = computed(() => props.problems.length > 0)

// An error in the header pushes the output down. Whoever has scrolled goes on seeing the same.
const problemArea = ref<HTMLElement | null>(null)
let problemHeight = 0
watch(() => props.problems, () => {
  const height = problemArea.value?.offsetHeight ?? 0
  outputPaneRef.value?.scrollBy(height - problemHeight)
  problemHeight = height
}, { flush: 'post' })

defineExpose({
  reset: (options?: { keepsPlace?: boolean }) => outputPaneRef.value?.reset(options),
  settle: () => outputPaneRef.value?.settle(),
  scrollToBottom: () => outputPaneRef.value?.scrollToBottom(),
  display,
})
</script>

<template>
  <div class="header">
    <ResultsToolbar :has-title="hasTitle" :is-stale="isKept || (isDirty && !isRunComing)" />
    <div ref="problemArea">
      <CompileProblem v-if="isKept" :problems="problems" />
    </div>
  </div>
  <div class="output-container">
    <OutputPane ref="outputPaneRef" :is-kept="isKept" />
  </div>
</template>

<style scoped>
/* Stays at the top as the output scrolls, and reads as chrome rather than as the first
   result. */
.header {
  flex-shrink: 0;
  background: var(--surface-muted);
  border-bottom: 1px solid var(--border);
}

.output-container {
  flex: 1;
  min-height: 0;
  background: var(--surface);
  color: var(--fg);
}
</style>
