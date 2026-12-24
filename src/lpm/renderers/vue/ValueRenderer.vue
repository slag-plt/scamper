<script setup lang="ts">
import { Value } from '../../index'
import { computed, inject, PropType, provide } from 'vue'
import type { ProgramRenderers, Shown } from '../../program-renderers'
import { currentTheme } from '../../../theme'
import { CIRCULAR, hasLoop } from '../loops'
import VueRenderer from '../vue'
import CodeElement from './components/CodeElement.vue'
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
  /**
   * The renderers of the program that made the value, if it has any. A value inside
   * another has those of that one, unless it was made later.
   */
  program: { type: Object as PropType<ProgramRenderers>, default: undefined },
})

// How deep a value is drawn with components. Each level takes a lot of stack,
// and running out of it breaks the whole output pane (#812).
const MAX_DEPTH = 100

const parent = inject(NestingKey, null)
const depth = parent === null ? 0 : parent.depth + 1

// The values inside this one share its program, and the limits on that.
const given = inject(RenderOptionsKey, null)
const isOutermost = parent === null || props.program !== undefined
const options = computed(() =>
  isOutermost
    ? { ...given?.value, program: props.program?.restart(currentTheme.value) }
    : (given?.value ?? {}),
)
if (isOutermost) provide(RenderOptionsKey, options)

// What the program shows in place of the value, if it does.
const replaced = computed((): Shown | undefined => {
  // Only something with a renderer of its own can show itself inside itself.
  if (parent?.isWithin(props.value)) return { text: CIRCULAR }
  return depth >= MAX_DEPTH || parent?.hasAsked
    ? undefined
    : VueRenderer.replace(props.value, options.value)
})
const words = computed(() =>
  replaced.value !== undefined && 'text' in replaced.value
    ? replaced.value.text
    : undefined,
)
const shown = computed(() =>
  replaced.value !== undefined && 'value' in replaced.value
    ? replaced.value.value
    : props.value,
)

const isCustom = computed(() =>
  VueRenderer.hasCustomRendererFor(shown.value, options.value.category),
)
const looped = computed(
  () =>
    !isCustom.value &&
    (replaced.value !== undefined || !parent?.loopFree.value) &&
    hasLoop(shown.value),
)
// A library's own component can draw a value that is not a part of the one it
// was given -- what a file chooser's callback returns -- so nothing is known
// about the values inside it, and each is searched for loops itself.
const loopFree = computed(() => !isCustom.value && !looped.value)
provide(NestingKey, {
  depth,
  loopFree,
  isWithin: (v) => v === props.value || (parent?.isWithin(v) ?? false),
})

const resolvedComponent = computed(() =>
  depth >= MAX_DEPTH || looped.value
    ? PlainTextRenderer
    : VueRenderer.render(shown.value, options.value),
)
</script>

<template>
  <CodeElement v-if="words !== undefined">{{ words }}</CodeElement>
  <component :is="resolvedComponent" v-else :value="shown" />
</template>

<style scoped></style>
