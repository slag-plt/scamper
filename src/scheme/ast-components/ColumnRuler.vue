<script setup lang="ts">
import { onMounted, onUnmounted, ref } from 'vue'
import CodeElement from '../../lpm/renderers/vue/components/CodeElement.vue'
import { PRINT_WIDTH } from '../style'

/**
 * Measures how many characters of code fit on a line where it stands. It takes
 * no room itself. A window has one, rather than each of its values: a class with
 * the margins that they have makes it as wide as they are.
 */
const emit = defineEmits<{ columns: [columns: number] }>()

/** How many characters wide the sample is; one alone would be too rough. */
const SAMPLE = 10

const line = ref<HTMLElement | null>(null)
let observer: ResizeObserver | null = null

function measure(line: HTMLElement, sample: Element) {
  const character = sample.getBoundingClientRect().width / SAMPLE
  const width = line.getBoundingClientRect().width
  // A window that is not on screen has no width, and keeps what it had.
  if (character === 0 || width === 0) return
  // Less a pixel, since the browser rounds the size of the sample.
  emit('columns', Math.min(PRINT_WIDTH, Math.floor((width - 1) / character)))
}

onMounted(() => {
  const sample = line.value?.firstElementChild
  if (line.value === null || !sample) return
  const measureLine = measure.bind(null, line.value, sample)
  observer = new ResizeObserver(measureLine)
  observer.observe(line.value)
  measureLine()
})
onUnmounted(() => {
  observer?.disconnect()
})
</script>

<template>
  <div ref="line" class="column-ruler" aria-hidden="true">
    <CodeElement :style="{ width: `${SAMPLE}ch` }" />
  </div>
</template>

<style scoped>
.column-ruler {
  height: 0;
  overflow: hidden;
  visibility: hidden;
}

.column-ruler > code {
  display: inline-block;
}
</style>
