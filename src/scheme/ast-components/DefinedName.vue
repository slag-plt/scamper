<script setup lang="ts">
import {
  computed,
  inject,
  nextTick,
  onUnmounted,
  provide,
  ref,
  useId,
  watch,
} from 'vue'
import CodeElement from '../../lpm/renderers/vue/components/CodeElement.vue'
import { RenderOptionsKey } from '../../lpm/renderers/vue/render-options'
import type { Exp } from '../ast'
import { ChangedPathKey } from './changed-path'
import ExpRenderer from './ExpRenderer.vue'

/**
 * A name in a step of a trace, with a pop-up that shows what it stands for
 * (#874). Pointing at the name shows it until the pointer leaves both; a click,
 * a tap, or Enter shows it until the next one. The names in it work the same.
 */
const props = defineProps<{ name: string; definition: () => Exp }>()

const popupId = useId()
const root = ref<HTMLElement | null>(null)
const popup = ref<HTMLElement | null>(null)

const shown = ref<'no' | 'pointed-at' | 'pinned'>('no')
const isShown = computed(() => shown.value !== 'no')
// Drawn only while it is shown, since a trace can have very many names, and only
// once, since the pop-ups of the names in it would close.
const exp = computed(() => (isShown.value ? props.definition() : null))

// What a step highlights is a place in the step, not in a definition.
provide(ChangedPathKey, ref(null))
// An element is in one place on a page, so drawing it here would take it out of
// the step.
const options = inject(RenderOptionsKey, null)
provide(
  RenderOptionsKey,
  computed(() => ({ ...options?.value, leaveElements: true })),
)

/** The least room between the pop-up and the edge of the window. */
const MARGIN = 8
const place = ref({ left: '0', top: '0' })

const nameElement = () => root.value?.querySelector('code')

async function show(how: 'pointed-at' | 'pinned') {
  const wasShown = isShown.value
  shown.value = how
  if (wasShown) return
  window.addEventListener('pointerdown', onPointerDown, true)
  window.addEventListener('keydown', onKeyDown, true)
  window.addEventListener('scroll', onScroll, true)
  window.addEventListener('resize', hide)
  await nextTick()
  const name = nameElement()?.getBoundingClientRect()
  if (name === undefined || popup.value === null) return
  // Above everything else, so no pane that scrolls can cut it off. jsdom and
  // older browsers do not have it.
  if (typeof popup.value.showPopover === 'function') popup.value.showPopover()
  const { width, height } = popup.value.getBoundingClientRect()
  const fitsBelow = name.bottom + height + MARGIN <= window.innerHeight
  const left = Math.min(name.left, window.innerWidth - width - MARGIN)
  const top = fitsBelow ? name.bottom : name.top - height
  place.value = {
    left: `${String(Math.max(MARGIN, left))}px`,
    top: `${String(Math.max(MARGIN, top))}px`,
  }
}

function hide() {
  // Focus would otherwise go to the top of the page.
  if (popup.value?.contains(document.activeElement)) {
    nameElement()?.focus({ preventScroll: true })
  }
  shown.value = 'no'
  window.removeEventListener('pointerdown', onPointerDown, true)
  window.removeEventListener('keydown', onKeyDown, true)
  window.removeEventListener('scroll', onScroll, true)
  window.removeEventListener('resize', hide)
}

function toggle() {
  if (shown.value === 'pinned') hide()
  else void show('pinned')
}

/** Hides on a click elsewhere. The pop-up is inside `root`. */
function onPointerDown(e: Event) {
  if (!root.value?.contains(e.target as Node)) hide()
}

/** Hides when focus goes elsewhere, as with Tab from the end of the pop-up. */
function onFocusOut(e: FocusEvent) {
  if (e.relatedTarget !== null && !root.value?.contains(e.relatedTarget as Node))
    hide()
}

/** Shows it to a mouse. A finger does not point, so for that there is the tap. */
function onPointerEnter(e: PointerEvent) {
  if (e.pointerType !== 'touch' && !isShown.value) void show('pointed-at')
}

/** Hides if the name moves away from the pop-up. */
function onScroll(e: Event) {
  if ((e.target as Node).contains(root.value)) hide()
}

function onKeyDown(e: KeyboardEvent) {
  if (e.key !== 'Escape') return
  // Only the pop-up is dismissed, not a panel or menu around it as well.
  e.stopPropagation()
  hide()
}

// Another step can draw its own name with this component.
watch(() => props.definition, hide)
onUnmounted(hide)
</script>

<template>
  <span
    ref="root"
    @pointerenter="onPointerEnter"
    @pointerleave="shown === 'pointed-at' && hide()"
    @click="shown === 'pointed-at' && show('pinned')"
    @focusout="onFocusOut"
    ><CodeElement
      class="defined-name"
      role="button"
      :aria-expanded="isShown"
      :aria-controls="isShown ? popupId : undefined"
      @click="toggle"
      @keydown.enter.exact="toggle"
      @keydown.space.exact.prevent="toggle"
      >{{ name }}</CodeElement
    ><span
      v-if="exp !== null"
      :id="popupId"
      ref="popup"
      class="definition"
      popover="manual"
      role="group"
      :aria-label="`Definition of ${name}`"
      :style="place"
      ><ExpRenderer :value="exp" /></span
  ></span>
</template>

<style scoped>
.defined-name {
  cursor: help;
  text-decoration: underline dotted
    color-mix(in srgb, currentColor 45%, transparent);
  text-underline-offset: 0.2em;
}

.definition {
  position: fixed;
  inset: auto;
  z-index: var(--z-popover);
  margin: 0;
  max-width: calc(100vw - 16px);
  /* Fits above or below the name, wherever that is. */
  box-sizing: border-box;
  max-height: calc(50vh - 2em);
  overflow: auto;
  padding: 0.4em 0.6em;
  background: var(--surface);
  color: var(--fg);
  border: 1px solid var(--border);
  border-radius: var(--radius-lg);
  box-shadow: var(--shadow-lg);
  /* A moment late, so none opens when the pointer only passes a name. Until
     then it is hidden and not just clear, so as not to catch the pointer. */
  animation: definition-appears 0.1s 0.15s backwards;
}

@keyframes definition-appears {
  from {
    opacity: 0;
    visibility: hidden;
  }
}
</style>
