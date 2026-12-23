<!-- A color as a small square of it. The components are its tooltip and its
     accessible name, so a list of colors stays readable (#785). A failed test
     writes them out after the square; see `TestResultRenderer.vue`. -->
<script setup lang="ts">
import { computed } from 'vue'
import TextRenderer from '../../../lpm/renderers/text'
import { Hsv, Rgb } from '../color'
import { swatchStyle } from './swatch'

const props = defineProps<{ value: Rgb | Hsv }>()

const label = computed(() => TextRenderer.render(props.value))
</script>

<template>
  <span class="color" role="img" :aria-label="label" :title="label">
    <span :style="swatchStyle(value)"></span>
  </span>
</template>
