<script setup lang="ts">
import type { TraceOutput, TraceStart } from '../../lpm/trace'
import type { Exp } from '../ast'
import ExpRenderer from './ExpRenderer.vue'

// One step of a trace. Deliberately no "-->" marker: every web surface gives a
// step a container of its own -- a row in the output pane, a page in the trace
// window -- so the arrow says nothing the view does not.
defineProps<{ value: TraceStart | TraceOutput }>()
</script>

<template>
  <div class="scamper-trace">
    <ExpRenderer :value="(value.output as Exp)" />
  </div>
</template>

<style scoped></style>
