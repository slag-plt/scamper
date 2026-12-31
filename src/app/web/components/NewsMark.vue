<script setup lang="ts">
import { counted } from '../composables/use-run-announcer'
import type { OutputNews } from '../composables/use-output-news'

/**
 * Says on the tab of a panel, or its button in the taskbar, that it has something new: the
 * number of errors, or else a dot. For a screen reader it is part of the name.
 */
defineProps<{ news: OutputNews }>()
</script>

<template>
  <span v-if="news.errors > 0" class="errors">
    <i class="fa-solid fa-circle-exclamation" aria-hidden="true"></i>
    <span aria-hidden="true">{{ news.errors }}</span>
    <span class="sr-only">{{ counted(news.errors, 'error') }}</span>
  </span>
  <span v-else>
    <span class="dot" aria-hidden="true"></span>
    <span class="sr-only">new results</span>
  </span>
</template>

<style scoped>
.errors {
  margin-left: 0.25em;
  color: var(--error);
}

.errors > i {
  margin-right: 0.3em;
}

.dot {
  display: inline-block;
  margin-left: 0.25em;
  width: 0.5em;
  height: 0.5em;
  border-radius: 50%;
  background: var(--brand);
  vertical-align: 0.1em;
}
</style>
