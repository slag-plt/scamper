<script setup lang="ts">
import { computed } from 'vue'
import type { Value } from '../../../lang'
import DOMElementRenderer from './DOMElementRenderer.vue'
import ValueRenderer from '../ValueRenderer.vue'

/**
 * Shows a box-and-pointer drawing (see draw.ts). The values in it that are not
 * boxes, such as images, are shown by the components they always are.
 */
const props = defineProps<{
  /** Makes the drawing, with `render` for a value that is not boxes. */
  draw: (render: (v: Value) => HTMLElement) => HTMLElement
}>()

const shown = computed(() => {
  const others: { place: HTMLElement; value: Value }[] = []
  const drawing = props.draw((value) => {
    const place = document.createElement('div')
    others.push({ place, value })
    return place
  })
  return { drawing, others }
})
</script>

<template>
  <DOMElementRenderer :value="shown.drawing" />
  <Teleport v-for="({ place, value }, i) in shown.others" :key="i" :to="place">
    <ValueRenderer :value="value" />
  </Teleport>
</template>
