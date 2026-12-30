<script setup lang="ts">
import type { ScamperError } from '../../../lpm'
import ErrorRenderer from '../../../lpm/renderers/vue/components/ErrorRenderer.vue'

/**
 * Why the code does not compile, in the header of the output of the last program that did.
 * Only the first error, since the others often follow from it, and the editor marks them all.
 */
defineProps<{ problems: readonly ScamperError[] }>()
</script>

<template>
  <div class="problem">
    <ErrorRenderer :value="problems[0]" />
    <p v-if="problems.length > 1" class="more">
      and {{ problems.length - 1 }} more {{ problems.length === 2 ? 'error' : 'errors' }}
    </p>
  </div>
</template>

<style scoped>
.problem {
  padding: 0 var(--space-xs) var(--space-xs);
  /* Smaller than an error in the output: most of these are only about code that someone
     is still typing. */
  font-size: var(--text-sm);
  color: var(--fg);
}

.more {
  margin: var(--space-2xs) var(--space-lg) 0;
}
</style>
