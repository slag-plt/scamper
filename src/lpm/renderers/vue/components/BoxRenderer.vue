<script setup lang="ts">
import { computed } from 'vue'
import type { Value } from '../../../lang'
import { drawValue } from '../../draw'
import DOMElementRenderer from './DOMElementRenderer.vue'

/** Draws a value as boxes and pointers, which `draw.ts` makes as one element. */
const props = defineProps<{ value: Value }>()
const drawing = computed(() => drawValue(props.value))
</script>

<template>
  <DOMElementRenderer :value="drawing" />
</template>
