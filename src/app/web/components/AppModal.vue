<script setup lang="ts">
import { computed, onBeforeUnmount, onMounted, ref, shallowRef, useId, watch } from 'vue'

// A generic, themed modal dialog built on the native <dialog> element, meant to
// replace the browser's blocking prompt()/confirm()/alert() (issue #305). It is
// purely presentational: the caller owns the `open` state and fills the body /
// footer via slots. See use-modals.ts + ModalHost.vue for the imperative
// alert/confirm/prompt built on top of it.
//
// N.B., showModal()/close() are feature-detected: jsdom (the test environment)
// implements neither, so we fall back to toggling the `open` attribute. Real
// browsers get the full modal treatment -- ::backdrop, focus trapping, and Esc.
const props = withDefaults(
  defineProps<{
    open: boolean
    title?: string
    // When false, Esc and backdrop clicks do not dismiss the dialog.
    dismissable?: boolean
    // Raises the width cap for dialogs whose content is genuinely wide, e.g. a
    // side-by-side diff. Without it such content overflows the panel's own
    // border, since the default cap is narrow enough for prose. A screen reader
    // does not read such content out as the dialog opens.
    wide?: boolean
  }>(),
  { title: undefined, dismissable: true, wide: false },
)

const emit = defineEmits<{
  // A user-initiated dismissal (Esc or backdrop click); never fired for a
  // programmatic close driven by the `open` prop.
  dismiss: []
  'update:open': [value: boolean]
}>()

const dialogRef = ref<HTMLDialogElement | null>(null)

const titleId = useId()
const bodyId = useId()
const labelledBy = computed(() => (props.title ? titleId : undefined))

const TYPED_INTO = 'input, textarea, [contenteditable="true"]'

function sync(open: boolean) {
  const el = dialogRef.value
  if (!el) return
  if (open) {
    if (el.open) return
    if (typeof el.showModal === 'function') {
      const isTyping = document.activeElement?.matches(TYPED_INTO)
      el.showModal()
      // Whoever is typing does not stop at once, and their next space would press the
      // button that has the focus, before they could read any of this (#954).
      if (isTyping) el.focus()
    } else {
      el.setAttribute('open', '')
    }
  } else if (typeof el.close === 'function') {
    el.close()
  } else {
    el.removeAttribute('open')
  }
}

watch(() => props.open, sync)
onMounted(() => {
  if (props.open) sync(true)
})
// Closing a dialog gives the focus back to what had it before, and taking it off the
// page does not (#898).
onBeforeUnmount(() => {
  sync(false)
})

function onCancel(e: Event) {
  // The native `cancel` event precedes `close` when Esc is pressed. Block it
  // (and the ensuing close) when the dialog is not dismissable.
  if (!props.dismissable) e.preventDefault()
}

function onClose() {
  // The user dismissed the dialog only if it is shut while the caller still has
  // it open. `close` arrives as a later task, so by now the caller may have
  // closed the dialog itself, or closed and reopened it.
  if (!props.open || dialogRef.value?.open) return
  if (!props.dismissable) {
    // After a few times Esc, a browser shuts it without heeding `onCancel`.
    sync(true)
    return
  }
  emit('update:open', false)
  emit('dismiss')
}

const pressedOn = shallowRef<EventTarget | null>(null)

function onBackdropClick(e: MouseEvent) {
  // A click whose target is the <dialog> itself (not its panel) landed on the
  // backdrop. Route it through the same close path as Esc.
  if (!props.dismissable || e.target !== dialogRef.value) return
  // Not one that selected text up to there, or the second of a double click, whose first
  // one opened the dialog.
  if (pressedOn.value !== dialogRef.value || e.detail > 1) return
  const el = dialogRef.value
  if (el && typeof el.close === 'function') {
    el.close()
  } else {
    el?.removeAttribute('open')
    onClose()
  }
}
</script>

<template>
  <dialog
    ref="dialogRef"
    class="app-modal"
    :class="{ 'app-modal--wide': wide }"
    aria-modal="true"
    :aria-labelledby="labelledBy"
    :aria-describedby="wide ? undefined : bodyId"
    @cancel="onCancel"
    @close="onClose"
    @mousedown="pressedOn = $event.target"
    @click="onBackdropClick"
  >
    <div class="app-modal__panel">
      <h2 v-if="title" :id="titleId" class="app-modal__title">{{ title }}</h2>
      <div :id="bodyId" class="app-modal__body">
        <slot />
      </div>
      <div class="app-modal__footer">
        <slot name="footer" />
      </div>
    </div>
  </dialog>
</template>

<style scoped>
.app-modal {
  padding: 0;
  border: 1px solid var(--modal-border);
  border-radius: var(--radius-lg);
  background-color: var(--modal-bg);
  color: var(--fg);
  max-width: min(90vw, 32rem);
  box-shadow: var(--shadow-lg);
  outline: none;
}

.app-modal--wide {
  max-width: min(90vw, 76rem);
}

.app-modal::backdrop {
  background-color: var(--overlay);
}

.app-modal__panel {
  display: flex;
  flex-direction: column;
  gap: 1rem;
  padding: 1.25rem;
  min-width: 18rem;
}

.app-modal__title {
  margin: 0;
  font-size: 1.1rem;
  font-weight: 600;
}

.app-modal__body {
  display: flex;
  flex-direction: column;
  gap: 0.75rem;
}

.app-modal__footer {
  display: flex;
  justify-content: flex-end;
  gap: 0.5rem;
}
</style>
