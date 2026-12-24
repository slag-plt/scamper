<script setup lang="ts">
import { inject, type PropType } from 'vue'
import type { Value } from '../../../lang'
import TextRenderer from '../../text'
import { RenderOptionsKey } from '../render-options'
import CodeElement from './CodeElement.vue'

/** Draws a value as its text, for one that components cannot or should not draw. */
defineProps({
  // As in ValueRenderer.vue, so that Vue casts nothing (#444).
  value: { type: null as unknown as PropType<Value>, required: true },
})
const options = inject(RenderOptionsKey, null)
</script>

<template>
  <CodeElement>{{ TextRenderer.render(value, options ?? undefined) }}</CodeElement>
</template>
