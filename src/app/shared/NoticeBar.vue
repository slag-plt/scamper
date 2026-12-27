<script setup lang="ts">
/**
 * The notice for everyone (#920), as one line on top of a page. Whoever hides it does not
 * see it again in this browser, but does see the next one, also if that says the same.
 */
import { computed, onMounted, onUnmounted, ref } from 'vue'

import { notice } from '../web/connectivity'

/** Where the browser keeps when the notice was set that was hidden last. */
const KEY = 'scamper.notice.hidden'

function storedHidden(): string | null {
  try {
    return localStorage.getItem(KEY)
  } catch {
    return null // no storage
  }
}

const hidden = ref(storedHidden())

/** The notice, or null if there is none, or none to show. */
const shown = computed(() => notice.value?.at === hidden.value ? null : notice.value)

/** @param at when the notice was set, which tells it from any other */
function hide(at: string) {
  hidden.value = at
  try {
    localStorage.setItem(KEY, at)
  } catch {
    // It is hidden on this page regardless.
  }
}

/** Another tab can have hidden it, too. */
const onStorage = (e: StorageEvent) => { if (e.key === KEY) hidden.value = e.newValue }

/** A screen reader only reads out what comes into a page that it already knows. */
const READ_OUT_AFTER_MS = 500
const isReady = ref(false)

onMounted(() => {
  window.addEventListener('storage', onStorage)
  setTimeout(() => { isReady.value = true }, READ_OUT_AFTER_MS)
})
onUnmounted(() => { window.removeEventListener('storage', onStorage) })
</script>

<template>
  <div :class="{ bar: shown !== null }">
    <!-- For screen readers. Always there, or they could miss what comes into it. -->
    <p class="read-out" aria-live="polite">{{ isReady ? shown?.text : '' }}</p>
    <template v-if="shown !== null">
      <p class="text" aria-hidden="true">{{ shown.text }}</p>
      <button
        type="button"
        class="icon-button fa-solid fa-xmark"
        title="Hide this notice"
        aria-label="Hide this notice"
        @click="hide(shown.at)"
      ></button>
    </template>
  </div>
</template>

<style scoped>
.bar {
  display: flex;
  flex-shrink: 0;
  align-items: center;
  gap: var(--space-md);
  padding: var(--space-xs) var(--space-md);
  color: var(--selected-fg);
  background: var(--selected-bg);
  border-bottom: 1px solid var(--border);
}

.text {
  flex: 1;
  margin: 0;
  font-weight: 600;
  text-align: center;
  overflow-wrap: anywhere;
}

/* Out of sight, but not hidden from screen readers. */
.read-out {
  position: absolute;
  width: 1px;
  height: 1px;
  margin: 0;
  overflow: hidden;
  clip-path: inset(50%);
}
</style>
