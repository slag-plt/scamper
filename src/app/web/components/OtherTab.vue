<script setup lang="ts">
import { onMounted, onUnmounted } from 'vue'
import AppModal from './AppModal.vue'
import type { Elsewhere } from '../composables/use-one-tab'

/** Says that Scamper is used in another tab, and offers to use it here (see use-one-tab.ts). */
defineProps<{
  elsewhere: Elsewhere
  /** The file that the other tab could not save, if it was asked to. */
  unsaved: string | null
  isAsking: boolean
}>()

const emit = defineEmits<{ use: [] }>()

// After a few times Esc, a browser shuts any dialog. It would open again at once, but a key
// pressed before that would reach what is behind it.
function keepOpen(e: KeyboardEvent) {
  if (e.key === 'Escape') e.preventDefault()
}

onMounted(() => { window.addEventListener('keydown', keepOpen, { capture: true }) })
onUnmounted(() => { window.removeEventListener('keydown', keepOpen, { capture: true }) })
</script>

<template>
  <AppModal
    open
    :dismissable="false"
    :title="elsewhere === 'other'
      ? 'Scamper is open in another tab'
      : 'You are using Scamper in another tab'"
  >
    <p v-if="unsaved !== null" class="message" role="alert">
      The other tab could not save {{ unsaved }}. Go there first, so that you don't lose
      your work.
    </p>
    <p v-else-if="elsewhere === 'other'" class="message">
      Only one tab at a time can work with the files in this browser. If you use Scamper
      here, the other tab saves your work and closes.
    </p>
    <p v-else-if="elsewhere === 'saved'" class="message">Your work is saved.</p>
    <p v-else class="message">
      Close this tab, or use Scamper here with the newest version of your files.
    </p>
    <template #footer>
      <button
        type="button"
        class="modal-button modal-button--primary"
        :disabled="isAsking"
        @click="emit('use')"
      >
        Use Scamper here
      </button>
    </template>
  </AppModal>
</template>

<style scoped src="../../shared/dialog.css"></style>
<style scoped>
.message {
  margin: 0;
}
</style>
