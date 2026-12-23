<script setup lang="ts">
import { Value } from '../../index'
import { computed, inject, PropType, provide } from 'vue'
import VueRenderer, { CircularRenderer, PlainTextRenderer } from '../vue'
import { EnclosingKey } from './enclosing'

// Declared at runtime, not as `defineProps<{ value: Value }>()`: `Value` is a
// union including `boolean`, so the compiler would put `Boolean` in the prop's
// runtime type, and Vue casts an incoming `''` -- or the prop's own name -- to
// `true` for a Boolean prop. Every empty string then printed as `#t` (#444).
// `type: null` accepts anything and casts nothing, which is why
// createTextRenderer (vue.ts) declares its own `value` the same way.
const props = defineProps({
  value: { type: null as unknown as PropType<Value>, required: true },
})

// How deep a value is drawn with components. Each level takes a lot of stack,
// and running out of it breaks the whole output pane (#812).
const MAX_DEPTH = 100

const enclosing = inject(EnclosingKey, () => [])
provide(EnclosingKey, () => [...enclosing(), props.value])

const resolvedComponent = computed(() => {
  const values = enclosing()
  if (values.includes(props.value)) return CircularRenderer
  if (values.length >= MAX_DEPTH) return PlainTextRenderer
  return VueRenderer.render(props.value)
})
</script>

<template>
  <component :is="resolvedComponent" :value="value" />
</template>

<style scoped></style>
