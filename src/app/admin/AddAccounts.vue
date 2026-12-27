<script setup lang="ts">
/** Asks for whom to add, such as a whole class, and checks all of them first (#920). */
import { computed, nextTick, onMounted, onUnmounted, ref } from 'vue'

import { messageOf } from '../shared/use-fresh'
import AppModal from '../web/components/AppModal.vue'
import { peopleIn, withoutLines } from './people'
import { counted } from './run'
import type { AccountActions } from './use-account-actions'

const props = defineProps<{ actions: AccountActions }>()

const emit = defineEmits<{ close: [] }>()

const text = ref('')
const people = computed(() => peopleIn(text.value))

/** Those who cannot be added as they were written when that was checked, and why. */
const problems = ref<{ line: number; written: string; why: string }[]>([])
const isBusy = ref(false)
/** What a screen reader reads out: what is wrong, or why it could not be checked. */
const status = ref('')
const textArea = ref<HTMLTextAreaElement | null>(null)

/** Whether this is closed, so that nobody is added by it any more. */
let isOver = false

onMounted(() => { textArea.value?.focus() })
onUnmounted(() => { isOver = true })

/** Adds all of them, unless something is wrong with one. */
async function add() {
  // The button stays on meanwhile, since it would lose the focus.
  if (isBusy.value) return
  const checked = people.value
  isBusy.value = true
  status.value = 'Checking…'
  problems.value = []
  try {
    const legible = checked.filter(({ problem }) => problem === null)
    const whys = await props.actions.problemsWith(legible)
    const lines = text.value.split('\n')
    problems.value = checked.flatMap((person) => {
      const { line, problem } = person
      const why = problem ?? whys[legible.indexOf(person)]
      return why === null ? [] : [{ line, written: lines[line - 1].trim(), why }]
    })
  } catch (e) {
    status.value = messageOf(e)
    return
  } finally {
    isBusy.value = false
  }
  if (isOver) return
  if (problems.value.length > 0) {
    status.value = `Nobody is added yet. ${counted(problems.value.length, 'line')} cannot be used:`
    return
  }
  emit('close')
  // Once the dialog is gone, which gives the focus back to the button that opened it.
  await nextTick()
  props.actions.add(checked)
}

/** Takes out the lines that are wrong, since the text is still the one that was checked. */
function removeProblems() {
  text.value = withoutLines(text.value, problems.value.map(({ line }) => line))
  problems.value = []
  status.value = ''
  textArea.value?.focus()
}

/** The lines can be others now. */
function onInput() {
  if (problems.value.length === 0) return
  problems.value = []
  status.value = 'Changed since the lines were checked.'
}
</script>

<template>
  <AppModal open title="Add accounts" :dismissable="text === ''" @dismiss="emit('close')">
    <form id="add-accounts" class="form" @submit.prevent="add">
      <label class="explain" for="new-people">
        One person per line: their address, a comma or a tab, and their name. A class can be
        pasted from two columns of a spreadsheet, in either order.
      </label>
      <textarea
        id="new-people"
        ref="textArea"
        v-model="text"
        class="text-input"
        rows="8"
        spellcheck="false"
        autocapitalize="off"
        placeholder="ada@example.edu, Ada Lovelace"
        :readonly="isBusy"
        @input="onInput"
      ></textarea>
    </form>

    <p class="status" role="status">{{ status }}</p>
    <template v-if="problems.length > 0">
      <ul class="problems" role="list">
        <li v-for="{ line, written, why } in problems" :key="line">
          <span class="note">Line {{ line }}:</span> <strong>{{ written }}</strong><br />{{ why }}
        </li>
      </ul>
      <div class="row">
        <button type="button" class="modal-button" @click="removeProblems">
          Remove {{ problems.length === 1 ? 'This Line' : 'These Lines' }}
        </button>
      </div>
    </template>

    <template #footer>
      <button type="button" class="modal-button" @click="emit('close')">Cancel</button>
      <button
        type="submit"
        form="add-accounts"
        class="modal-button modal-button--primary"
        :disabled="people.length === 0"
      >
        Add {{ people.length === 0 ? 'Accounts' : counted(people.length, 'Account') }}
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
  width: 32rem;
  max-width: 100%;
}

textarea {
  font-family: var(--font-mono);
  resize: vertical;
}

.problems {
  max-height: 12rem;
  margin: 0;
  padding: 0;
  overflow-y: auto;
  list-style: none;
  font-size: 0.9rem;
}

.problems li {
  padding: 0.3rem 0.5rem;
  margin-bottom: 0.25rem;
  background: var(--test-error-bg);
  border-radius: var(--radius-sm);
  overflow-wrap: anywhere;
}
</style>
