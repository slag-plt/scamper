<script setup lang="ts">
/** The notice for everyone (#920): which there is now, and what to set it to. */
import { nextTick, onBeforeUnmount, ref } from 'vue'

import type { ServerAdmin } from '../../fs/server-admin'
import type { useChanges } from '../shared/use-changes'
import { checkNow, notice as current } from '../web/connectivity'
import { keepInPage, pageState } from './page-state'

const props = defineProps<{
  admin: ServerAdmin
  changes: ReturnType<typeof useChanges>
}>()

/** As many characters as the server takes. */
const MAX_LENGTH = 200

const input = ref<HTMLInputElement | null>(null)
/** What to set, with the end by the clock of this computer, or '' if it is to stay. */
const draft = ref(pageState().notice ?? { text: '', end: '' })
keepInPage({ notice: undefined })
// As when one has to sign in again, which loads the page anew.
onBeforeUnmount(() => { keepInPage({ notice: { ...draft.value } }) })

const timeOf = (at: string) => new Date(at).toLocaleString()

let isSetting = false

async function set() {
  // By a double click.
  if (isSetting) return
  isSetting = true
  await props.changes.change('Setting the notice', async () => {
    const { text, end } = draft.value
    await props.admin.setNotice(text, end === '' ? null : new Date(end))
    draft.value = { text: '', end: '' }
    await checkNow()
  }, 'The notice is set.')
  isSetting = false
}

async function remove() {
  await props.changes.change('Removing the notice', async () => {
    await props.admin.removeNotice()
    await checkNow()
  }, 'The notice is removed.')
  await nextTick()
  // The button is gone then, and one may have clicked somewhere else meanwhile.
  if (document.activeElement === document.body) input.value?.focus()
}
</script>

<template>
  <h2>Notice for everyone</h2>
  <p class="aside">
    One line on top of the IDE, Projects, Labs and the documentation, also for people who
    are not signed in. It is there within a minute. Whoever hides it still sees the next one,
    also if that says the same.
  </p>

  <div v-if="current !== null" class="banner current">
    <strong>{{ current.text }}</strong>
    <span>
      Since {{ timeOf(current.at) }}<template v-if="current.endsAt !== null">,
      until {{ timeOf(current.endsAt) }}</template>
    </span>
    <button type="button" class="modal-button" @click="remove">Remove Notice</button>
  </div>
  <p v-else>There is none now.</p>

  <form @submit.prevent="set">
    <label class="text">
      What it says
      <input
        ref="input"
        v-model="draft.text"
        type="text"
        class="text-input"
        :maxlength="MAX_LENGTH"
        placeholder="Scamper is down on Friday from 5 to 6 pm."
        required
      />
    </label>
    <label>
      Ends by itself (optional)
      <input v-model="draft.end" type="datetime-local" class="text-input" />
    </label>
    <button type="submit" class="modal-button">
      {{ current === null ? 'Set Notice' : 'Replace Notice' }}
    </button>
  </form>
  <p :class="{ banner: changes.notice.value !== '' }" role="status">
    {{ changes.notice.value }}
  </p>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped src="../shared/page.css"></style>
<style scoped>
h2 {
  margin: var(--space-3xl) 0 0;
  font-size: 1.1rem;
}

p {
  max-width: 42rem;
  line-height: var(--leading-normal);
}

.current,
form {
  display: flex;
  flex-wrap: wrap;
  gap: var(--space-md) var(--space-xl);
}

.current {
  align-items: center;
}

.current strong {
  overflow-wrap: anywhere;
}

form {
  align-items: end;
  margin: var(--space-xl) 0;
}

label {
  display: flex;
  flex-direction: column;
  gap: var(--space-xs);
}

.text {
  flex: 1 1 20rem;
}
</style>
