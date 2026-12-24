<script setup lang="ts">
import type { PropType } from 'vue'
import type { Value } from '../../../lang'
import { drawValue } from '../../draw'
import BoxDrawing from './BoxDrawing.vue'

/** Draws a value as boxes and pointers. */
defineProps({
  // As in ValueRenderer.vue, so that Vue casts nothing (#444).
  value: { type: null as unknown as PropType<Value>, required: true },
})
</script>

<template>
  <BoxDrawing :draw="(render) => drawValue(value, render)" />
</template>
