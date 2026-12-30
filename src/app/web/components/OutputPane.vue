<script setup lang="ts">
import { computed, inject, provide, ref, watch } from 'vue'
import { useOutputPane } from '../composables/use-output-pane'
import { provideColumns } from '../composables/use-columns'
import { provideRenderOptions } from '../composables/use-render-options'
import ColumnRuler from '../../../scheme/ast-components/ColumnRuler.vue'
import FormattedValue from '../../../scheme/ast-components/FormattedValue.vue'
import { ErrorLocatorKey } from '../../../lpm/renderers/vue/error-locator'
import SourceCaption from './SourceCaption.vue'
import { showSourceWithOutput } from '../output-prefs'
import { formatMode } from '../editor-prefs'

const props = defineProps<{
  /** Whether this is of an earlier program, as the code does not compile now. */
  isKept?: boolean
}>()

const scrollEl = ref<HTMLDivElement | null>(null)
const {
  reset, settle, height, hasValues, blocks, virtualizer, display, scrollToBottom, scrollBy,
} = useOutputPane(scrollEl)

const isEmpty = computed(() =>
  !hasValues.value && !(showSourceWithOutput.value && blocks.value.length > 0))

// The places of errors that were kept are those of code that has changed since.
const locator = inject(ErrorLocatorKey, null)
if (locator !== null) {
  provide(ErrorLocatorKey, {
    ...locator,
    isCurrent: computed(() => locator.isCurrent.value && !props.isKept),
  })
}

provideRenderOptions()
const setColumns = provideColumns()

// Showing the captions changes the height of every row that has one, and the
// virtualizer places rows from measurements it has already cached -- so without
// this the captions keep their hidden height of zero and are drawn underneath
// the output they belong to.
//
// `flush: 'post'` is the whole trick: a default (pre) watcher runs before the
// DOM updates, so the re-measure would read the heights the rows still have
// rather than the ones they are about to get, and cache the zeros right back.
// Relaxed formatting does the same thing by a different route: it re-plans
// every layout in the pane, so a cond clause that drew on one line now draws on
// two. Same stale-measurement problem, same fix.
//
// A new width needs none of this. The virtualizer sees each row on screen change
// size, and to forget the others would scroll the reader away from their place.
watch(
  [showSourceWithOutput, formatMode],
  () => {
    virtualizer.value.measure()
  },
  { flush: 'post' },
)

defineExpose({ display, reset, settle, scrollToBottom, scrollBy })
</script>

<template>
  <div ref="scrollEl" class="output-scroll" :class="{ kept: isKept }">
    <p v-if="isEmpty" class="output-empty"><em>(Program output)</em></p>
    <div
      :style="{
        position: 'relative',
        height: height + 'px',
        width: '100%',
      }"
    >
      <div
        v-for="row in virtualizer.getVirtualItems()"
        :key="row.index"
        :ref="(el) => virtualizer.measureElement(el as Element | null)"
        :data-index="row.index"
        :class="blocks[row.index].attrs"
        :style="{
          position: 'absolute',
          top: 0,
          left: 0,
          width: '100%',
          boxSizing: 'border-box',
          transform: `translateY(${row.start}px)`,
        }"
      >
        <SourceCaption
          v-if="blocks[row.index].source !== undefined"
          :source="blocks[row.index].source!"
        />
        <FormattedValue
          v-else-if="'value' in blocks[row.index]"
          :value="blocks[row.index].value"
          :program="blocks[row.index].program"
        />
      </div>
    </div>
    <ColumnRuler class="output-ruler" @columns="setColumns" />
  </div>
</template>

<style scoped>
.output-scroll {
  overflow: auto;
  /* Room for a scroll bar at all times. If one could take it from the values as
     it appears, laying them out again could make it disappear, and so on. */
  scrollbar-gutter: stable;
  height: 100%;
  white-space: pre-wrap;
  content-visibility: auto;
}

/* What is kept of an earlier program looks asleep, but can still be read: at 5.3:1 or
   more, which none of the colors of code would be. */
.kept {
  opacity: 0.7;
  --syntax-keyword: var(--fg);
  --syntax-definition: var(--fg);
  --syntax-string: var(--fg);
  --syntax-number: var(--fg);
  --syntax-comment: var(--fg);
  --syntax-punctuation: var(--fg);
  --syntax-variable: var(--fg);
}

.kept :deep(.error-calls),
.kept :deep(.error-origin) {
  opacity: 1;
}

.output-empty {
  margin: 0;
  padding: var(--space-md);
  opacity: 0.75;
}

/* Outer Trace Block */
.trace-top {
  height: 0.75em;
  position: relative;
}
.trace-top::after {
  content: "";
  position: absolute;
  top: 0.25em;
  bottom: 0;
  left: 0;
  right: 0;
  background-color: var(--surface-muted);
  border: 0.1em solid var(--border);
  border-bottom: none;
  border-top-left-radius: 0.5em;
  border-top-right-radius: 0.5em;
  z-index: -1;
}

.trace-item {
  position: relative;
  padding: 0.25em 0.5em;
}
.trace-item::after {
  content: "";
  position: absolute;
  top: 0;
  bottom: 0;
  left: 0;
  right: 0;
  background-color: var(--surface-muted);
  border-left: 0.1em solid var(--border);
  border-right: 0.1em solid var(--border);
  z-index: -1;
}

.trace-bottom {
  height: 0.75em;
  position: relative;
}
.trace-bottom::after {
  content: "";
  position: absolute;
  top: 0;
  bottom: 0.25em;
  left: 0;
  right: 0;
  background-color: var(--surface-muted);
  border: 0.1em solid var(--border);
  border-top: none;
  border-bottom-left-radius: 0.5em;
  border-bottom-right-radius: 0.5em;
  z-index: -1;
}

/* Inner Trace Steps Block */
.trace-steps-top {
  height: 0.5em;
  position: relative;
}
.trace-steps-top::before {
  content: "";
  position: absolute;
  top: 0;
  bottom: 0;
  left: 0;
  right: 0;
  background-color: var(--surface-muted);
  border-left: 0.1em solid var(--border);
  border-right: 0.1em solid var(--border);
  z-index: -2;
}
.trace-steps-top::after {
  content: "";
  position: absolute;
  top: 0.25em;
  bottom: 0;
  left: 1em;
  right: 1em;
  background-color: var(--surface);
  border: 0.1em dashed var(--border);
  border-bottom: none;
  border-top-left-radius: 0.5em;
  border-top-right-radius: 0.5em;
  z-index: -1;
}

.trace-steps-item {
  position: relative;
  padding: 0.25em 1.5em;
}
.trace-steps-item::before {
  content: "";
  position: absolute;
  top: 0;
  bottom: 0;
  left: 0;
  right: 0;
  background-color: var(--surface-muted);
  border-left: 0.1em solid var(--border);
  border-right: 0.1em solid var(--border);
  z-index: -2;
}
.trace-steps-item::after {
  content: "";
  position: absolute;
  top: 0;
  bottom: 0;
  left: 1em;
  right: 1em;
  background-color: var(--surface);
  border-left: 0.1em dashed var(--border);
  border-right: 0.1em dashed var(--border);
  z-index: -1;
}

.trace-steps-bottom {
  height: 0.5em;
  position: relative;
}
.trace-steps-bottom::before {
  content: "";
  position: absolute;
  top: 0;
  bottom: 0;
  left: 0;
  right: 0;
  background-color: var(--surface-muted);
  border-left: 0.1em solid var(--border);
  border-right: 0.1em solid var(--border);
  z-index: -2;
}
.trace-steps-bottom::after {
  content: "";
  position: absolute;
  top: 0;
  bottom: 0.25em;
  left: 1em;
  right: 1em;
  background-color: var(--surface);
  border: 0.1em dashed var(--border);
  border-top: none;
  border-bottom-left-radius: 0.5em;
  border-bottom-right-radius: 0.5em;
  z-index: -1;
}

.base-item {
  padding: 0.25em;
}

/* As wide as a value. */
.output-ruler {
  margin: 0 0.25em;
}
</style>
