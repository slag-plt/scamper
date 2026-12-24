<script setup lang="ts">
import { provide, ref } from 'vue'
import type { Value } from '../../../lpm/lang'
import { drawEnvironment } from '../../../lpm/renderers/draw'
import BoxDrawing from '../../../lpm/renderers/vue/components/BoxDrawing.vue'
import { RenderOptionsKey } from '../../../lpm/renderers/vue/render-options'

/**
 * The Environment panel's contents: each binding the last finished run made, drawn as
 * its name pointing to a box-and-pointer drawing of its value.
 */
defineProps<{
  /** That run's bindings, or null when no run has finished yet. */
  bindings: [string, Value][] | null
}>()

// Whatever the View menu says: showing what values are made of is what the
// panel is for. The elements are left in the output, where the program put them.
provide(RenderOptionsKey, ref({ category: 'debug', leaveElements: true }))
</script>

<template>
  <div class="env-contents">
    <p v-if="bindings === null" class="env-note">
      Run the program to see what it defines.
    </p>
    <p v-else-if="bindings.length === 0" class="env-note">
      The last run defined nothing.
    </p>
    <BoxDrawing v-else :draw="(render) => drawEnvironment(bindings ?? [], render)" />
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
