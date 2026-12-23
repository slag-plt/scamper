<!-- A color as a small square of it. The components are its tooltip and its
     accessible name, so a list of colors stays readable (#785). -->
<script setup lang="ts">
import { computed } from 'vue'
import { Hsv, Rgb } from '../color'
import { swatchLabel, swatchStyle } from './swatch'

const props = defineProps<{ value: Rgb | Hsv }>()

const label = computed(() => swatchLabel(props.value))
</script>

<template>
  <span role="img" :aria-label="label" :title="label" :style="swatchStyle(value)"></span>
</template>
