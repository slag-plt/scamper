<script setup lang="ts">
import { computed, onMounted, onUnmounted, ref, watch } from 'vue'
import { Drawing, drawing_render, drawing_clearDrawing, drawing_canvasClass, drawing_drawingDescription, drawing_drawingWidth, drawing_drawingHeight } from '../drawing'
import { onThemeChange, readColorToken } from '../../../theme'

const props = defineProps<{ value: Drawing }>()
const canvas = ref<HTMLCanvasElement | null>(null)

// Computed, so a repaint on a theme change does not rebuild the string.
const description = computed(() => drawing_drawingDescription(props.value))

function renderDrawing() {
  const d = props.value
  if (canvas.value) {
    canvas.value.width = Math.ceil(drawing_drawingWidth(d))
    canvas.value.height = Math.ceil(drawing_drawingHeight(d))
    // Themed background for display so the drawing blends into the page instead
    // of being a white box on a dark background.
    drawing_clearDrawing(canvas.value, readColorToken('--canvas-surface'))
    drawing_render(0, 0, d, canvas.value)
  }
}

onMounted(renderDrawing)
watch(() => props.value, renderDrawing, { deep: true })
// Repaint on theme toggle (see PlotRenderer.vue for the same pattern).
const unsubscribe = onThemeChange(renderDrawing)
onUnmounted(unsubscribe)
</script>

<template>
  <canvas ref="canvas" :class="drawing_canvasClass" :aria-label="description"></canvas>
</template>
