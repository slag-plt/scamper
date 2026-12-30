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

// What is above the output pushes it down. Whoever has scrolled goes on seeing the same.
const above = ref<HTMLElement | null>(null)
let heightAbove = 0
watch(() => props.problems, () => {
  const height = above.value?.offsetHeight ?? 0
  outputPaneRef.value?.scrollBy(height - heightAbove)
  heightAbove = height
}, { flush: 'post' })

defineExpose({
  reset: (options?: { keepsPlace?: boolean }) => outputPaneRef.value?.reset(options),
  settle: () => outputPaneRef.value?.settle(),
  scrollToBottom: () => outputPaneRef.value?.scrollToBottom(),
  display,
})
</script>

<template>
  <ResultsToolbar :has-title="hasTitle" :is-stale="isKept || (isDirty && !isRunComing)" />
  <div ref="above" class="above">
    <CompileProblem v-if="isKept" :problems="problems" />
  </div>
  <div class="output-container">
    <OutputPane ref="outputPaneRef" :is-kept="isKept" />
  </div>
</template>

<style scoped>
.above {
  flex-shrink: 0;
}

.output-container {
  flex: 1;
  min-height: 0;
  background: var(--surface);
  color: var(--fg);
}
</style>
