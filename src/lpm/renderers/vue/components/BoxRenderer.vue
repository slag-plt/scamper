<script setup lang="ts">
import { inject, type PropType } from 'vue'
import type { Value } from '../../../lang'
import { drawValue } from '../../draw'
import { RenderOptionsKey } from '../render-options'
import BoxDrawing from './BoxDrawing.vue'

/** Draws a value as boxes and pointers. */
defineProps({
  // As in ValueRenderer.vue, so that Vue casts nothing (#444).
  value: { type: null as unknown as PropType<Value>, required: true },
})
const options = inject(RenderOptionsKey, null)
</script>

<template>
  <BoxDrawing
    :draw="(render) => drawValue(value, render, undefined, options?.program)"
  />
</template>
