<script setup lang="ts">
import { computed } from 'vue'
import type { Value } from '../../../lpm/lang'
import { drawEnvironment } from '../../../lpm/renderers/draw'
import DOMElementRenderer from '../../../lpm/renderers/vue/components/DOMElementRenderer.vue'

/**
 * The Environment panel's contents: each binding the last run made, drawn as
 * its name pointing to a box-and-pointer drawing of its value.
 */
const props = defineProps<{
  /** The last run's bindings, or null when nothing has run yet. */
  bindings: [string, Value][] | null
}>()

/** Drawn again only when a run brings new bindings. */
const drawing = computed(() =>
  props.bindings === null || props.bindings.length === 0
    ? null
    : drawEnvironment(props.bindings),
)
</script>

<template>
  <div class="env-contents">
    <p v-if="bindings === null" class="env-note">
      Run the program to see what it defines.
    </p>
    <p v-else-if="bindings.length === 0" class="env-note">
      The last run defined nothing.
    </p>
    <DOMElementRenderer v-else-if="drawing !== null" :value="drawing" />
  </div>
</template>

<style scoped>
.env-contents {
  flex: 1;
  min-height: 0;
  overflow: auto;
  padding: var(--space-md) var(--space-lg);
  font-family: var(--font-mono);
}

.env-note {
  margin: 0;
  font-family: var(--font-sans);
  font-style: italic;
}
</style>
