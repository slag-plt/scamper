<script setup lang="ts">
import { Value } from '../../index'
import { computed, inject, PropType, provide } from 'vue'
import { hasLoop } from '../loops'
import VueRenderer from '../vue'
import PlainTextRenderer from './components/PlainTextRenderer.vue'
import { NestingKey } from './nesting'
import { RenderOptionsKey } from './render-options'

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

const options = inject(RenderOptionsKey, null)
const parent = inject(NestingKey, null)
const depth = parent === null ? 0 : parent.depth + 1
const isCustom = computed(() =>
  VueRenderer.hasCustomRendererFor(props.value, options?.value.category),
)
const looped = computed(
  () => !isCustom.value && !parent?.loopFree.value && hasLoop(props.value),
)
// A library's own component can draw a value that is not a part of the one it
// was given -- what a file chooser's callback returns -- so nothing is known
// about the values inside it, and each is searched for loops itself.
const loopFree = computed(() => !isCustom.value && !looped.value)
provide(NestingKey, { depth, loopFree })

const resolvedComponent = computed(() =>
  depth >= MAX_DEPTH || looped.value
    ? PlainTextRenderer
    : VueRenderer.render(props.value, options?.value),
)
</script>

<template>
  <component :is="resolvedComponent" :value="value" />
</template>

<style scoped></style>
