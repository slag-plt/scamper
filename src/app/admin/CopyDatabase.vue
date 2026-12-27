<script setup lang="ts">
/**
 * Asks for the password once more, and then downloads a copy of the database (#920). Closing
 * this, or the page, ends that.
 */
import { nextTick, onMounted, onUnmounted, ref } from 'vue'

import type { ServerAdmin } from '../../fs/server-admin'
import { download } from '../shared/download'
import { formatSize } from '../shared/format-size'
import { messageOf } from '../shared/use-fresh'
import AppModal from '../web/components/AppModal.vue'

const props = defineProps<{
  admin: ServerAdmin
  /** Whose password it is. */
  email: string
}>()

const emit = defineEmits<{
  failed: []
  /** With what was done, which is nothing if one has cancelled it. */
  close: [done: string]
}>()

const input = ref<HTMLInputElement | null>(null)
const password = ref('')
const isBusy = ref(false)
/** Why it did not work. */
const problem = ref('')

const ending = new AbortController()

onMounted(() => { input.value?.focus() })
onUnmounted(() => { ending.abort() })

/** @returns what to call one that is made now, as `server-dump` does */
const nameOfCopy = () =>
  `scamper-${new Date().toISOString().slice(0, 19).replace(/[-:]/g, '').replace('T', '-')}.sql.gz`

async function copy() {
  if (isBusy.value) return
  isBusy.value = true
  problem.value = ''
  try {
    const name = nameOfCopy()
    const contents = await props.admin.copyDatabase(password.value, ending.signal)
    download(name, contents)
    emit('close', `Downloaded ${name} (${formatSize(contents.size)}).`)
  } catch (e) {
    problem.value = messageOf(e)
    isBusy.value = false
    emit('failed')
    await nextTick()
    input.value?.select()
  }
}
</script>

<template>
  <AppModal
    open
    title="Download a copy of the database"
    :dismissable="!isBusy"
    @dismiss="emit('close', '')"
  >
    <form id="copy-database" class="form" @submit.prevent="copy">
      <!-- Tells a password manager whose password this is. -->
      <input type="text" autocomplete="username" :value="email" readonly hidden />
      <label class="explain" for="own-password">Your password, once more</label>
      <input
        id="own-password"
        ref="input"
        v-model="password"
        type="password"
        class="text-input"
        autocomplete="current-password"
        :readonly="isBusy"
        required
      />
      <p v-if="problem !== ''" class="error" role="alert">{{ problem }}</p>
    </form>
    <p class="status" role="status">
      {{ isBusy ? 'Downloading… This can take minutes. It ends if you leave the page.' : '' }}
    </p>

    <template #footer>
      <button type="button" class="modal-button" @click="emit('close', '')">Cancel</button>
      <button
        type="submit"
        form="copy-database"
        class="modal-button modal-button--primary"
        :disabled="isBusy"
      >
        Download
      </button>
    </template>
  </AppModal>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped>
.form {
  display: flex;
  flex-direction: column;
  gap: 0.5rem;
}

.form,
.status {
  width: 24rem;
  max-width: 100%;
}

/* The color is beside the text, which would be hard to read in it when dark. */
.error {
  margin: 0;
  padding-left: 0.5rem;
  border-left: 3px solid var(--danger);
  font-size: 0.9rem;
}
</style>
