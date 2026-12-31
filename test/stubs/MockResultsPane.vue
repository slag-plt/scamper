<script setup lang="ts">
import { computed, ref } from 'vue'

const values = ref<unknown[]>([])

const display = {
  send: (value: unknown) => values.value.push(value),
  report: (error: unknown) => values.value.push(error),
  pushLevel: () => undefined,
  popLevel: () => undefined,
  get totalSends() {
    return values.value.length
  },
}

function reset(): void {
  values.value = []
}

function settle(): void {
  /* no-op */
}

function scrollToBottom(): void {
  /* no-op */
}

const results = computed(() => ({ values: values.value, errors: 0, isComplete: true }))

defineExpose({ display, reset, settle, scrollToBottom, results })
</script>

<template>
  <div role="status" aria-label="Results">
    <div v-for="(value, index) in values" :key="index">
      {{ value }}
    </div>
  </div>
</template>
