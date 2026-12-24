<script setup lang="ts">
import { onMounted, ref, watch } from 'vue'
import { drawing_canvasClass } from '../../image/drawing'
import { showScene } from '../paint'
import { Scene } from '../scene'

const props = defineProps<{ value: Scene }>()
const canvas = ref<HTMLCanvasElement | null>(null)

function render() {
  if (canvas.value) { showScene(canvas.value, props.value) }
}

onMounted(render)
watch(() => props.value, render)
</script>

<template>
  <canvas ref="canvas" :class="drawing_canvasClass"></canvas>
</template>
