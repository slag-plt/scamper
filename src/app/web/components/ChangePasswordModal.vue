<script setup lang="ts">
/**
 * Has whoever is signed in change their password (#920). Only an administrator can help
 * someone who has forgotten it, since there is no mail server.
 */
import { nextTick, onMounted, reactive, ref, useId } from 'vue'
import { changePassword, type AuthClient, type PasswordProblem } from '../auth-client'
import { modalAlert } from '../composables/use-modals'
import AppModal from './AppModal.vue'

const props = defineProps<{
  client: AuthClient
  /** Whose password it is. */
  email: string
}>()

const emit = defineEmits<{
  close: []
  /** The session has ended, so one has to sign in before anything else. */
  signedOut: []
}>()

const FIELDS = [
  { name: 'current', label: 'Current password', autocomplete: 'current-password' },
  { name: 'new', label: 'New password (at least 8 characters)', autocomplete: 'new-password' },
  { name: 'again', label: 'New password again', autocomplete: 'new-password' },
] as const

type Field = (typeof FIELDS)[number]['name']
type Problem = Omit<PasswordProblem, 'field'> & { field?: Field }

const formId = useId()
const form = ref<HTMLFormElement | null>(null)
const typed = reactive<Record<Field, string>>({ current: '', new: '', again: '' })
const isBusy = ref(false)
const problem = ref<Problem | null>(null)

/** Goes to `field`, where typing then replaces what is in it. */
function goTo(field: Field) {
  const input = form.value?.querySelector<HTMLInputElement>(`[name=${field}]`)
  input?.focus()
  input?.select()
}

onMounted(() => { goTo('current') })

/** Whether a try without an answer may have changed the password. */
let mayHaveChanged = false

async function submit() {
  if (isBusy.value) return
  isBusy.value = true
  // Taken away first, or a screen reader would not read out the same one twice.
  problem.value = null
  await nextTick()
  const outcome = typed.new === typed.again
    ? await changePassword(props.client, typed.current, typed.new)
    : { field: 'again' as const, message: 'The two new passwords are not the same.' }
  isBusy.value = false
  if (outcome === 'signed-out') emit('signedOut')
  else if (outcome === 'changed') await finish()
  else await explain(outcome)
}

async function finish() {
  emit('close')
  await nextTick()
  void modalAlert({
    title: 'Your password is changed',
    message: 'You are still signed in here, and signed out everywhere else.',
  })
}

async function explain({ field, message, isUnsure }: Problem) {
  if (isUnsure) mayHaveChanged = true
  const hint = field === 'current' && mayHaveChanged
    ? ' If it was before, it has changed, and the new one counts now.'
    : ''
  problem.value = { field, message: message + hint }
  await nextTick()
  goTo(field ?? 'current')
}
</script>

<template>
  <AppModal
    open
    title="Change your password"
    :dismissable="!isBusy"
    @dismiss="emit('close')"
  >
    <p class="explain">
      You stay signed in here. Everywhere else you have to sign in again, with the new
      password.
    </p>

    <form :id="formId" ref="form" class="fields" @submit.prevent="submit">
      <!-- Tells a password manager whose password this is. -->
      <input type="text" autocomplete="username" :value="email" readonly hidden />
      <label v-for="{ name, label, autocomplete } in FIELDS" :key="name">
        {{ label }}
        <input
          v-model="typed[name]"
          type="password"
          class="text-input"
          :name="name"
          :autocomplete="autocomplete"
          :aria-invalid="problem?.field === name"
          required
        />
      </label>
      <p v-if="problem !== null" class="error" role="alert">{{ problem.message }}</p>
    </form>

    <p class="note">
      If you have forgotten your current password, ask your instructor or system
      administrator for a new one.
    </p>

    <template #footer>
      <button type="button" class="modal-button" :disabled="isBusy" @click="emit('close')">
        Cancel
      </button>
      <button
        type="submit"
        class="modal-button modal-button--primary"
        :form="formId"
        :disabled="isBusy"
      >
        Change Password
      </button>
    </template>
  </AppModal>
</template>

<style scoped src="../../shared/dialog.css"></style>
<style scoped>
.fields {
  display: flex;
  flex-direction: column;
  gap: 0.75rem;
}

.fields label {
  display: flex;
  flex-direction: column;
  gap: 0.25rem;
  font-size: 0.9rem;
}

/* The color is beside the text, which would be hard to read in it when dark. */
.error {
  margin: 0;
  padding-left: 0.5rem;
  border-left: 3px solid var(--danger);
  font-size: 0.9rem;
}
</style>
