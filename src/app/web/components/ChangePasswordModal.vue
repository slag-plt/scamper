<script setup lang="ts">
/**
 * Has whoever is signed in change their password (#920). Only an administrator can help
 * someone who has forgotten it, since there is no mail server.
 */
import { nextTick, onMounted, reactive, ref, useId } from 'vue'
import { changePassword, signOutElsewhere, type AuthClient } from '../auth-client'
import { modalAlert } from '../composables/use-modals'
import AppModal from './AppModal.vue'

const props = defineProps<{
  client: AuthClient
  /** Whose password it is. */
  email: string
}>()

const emit = defineEmits<{ close: [] }>()

const FIELDS = [
  { name: 'current', label: 'Current password', autocomplete: 'current-password' },
  { name: 'new', label: 'New password (at least 8 characters)', autocomplete: 'new-password' },
  { name: 'again', label: 'New password again', autocomplete: 'new-password' },
] as const

type Field = (typeof FIELDS)[number]['name']

const formId = useId()
const form = ref<HTMLFormElement | null>(null)
const typed = reactive<Record<Field, string>>({ current: '', new: '', again: '' })
const isBusy = ref(false)
const problem = ref<{ field?: Field; message: string } | null>(null)

/** Goes to `field`, where typing then replaces what is in it. */
function goTo(field: Field) {
  const input = form.value?.querySelector<HTMLInputElement>(`[name=${field}]`)
  input?.focus()
  input?.select()
}

onMounted(() => { goTo('current') })

async function submit() {
  if (isBusy.value) return
  isBusy.value = true
  // Taken away first, or a screen reader would not read out the same one twice.
  problem.value = null
  await nextTick()
  problem.value = typed.new === typed.again
    ? await changePassword(props.client, typed.current, typed.new)
    : { field: 'again', message: 'The two new passwords are not the same.' }
  if (problem.value === null) await finish()
  isBusy.value = false
  await nextTick()
  if (problem.value !== null) goTo(problem.value.field ?? 'current')
}

/** Says that the password is changed, also if the dialog was closed meanwhile. */
async function finish() {
  const isOnlyHere = await signOutElsewhere(props.client)
  emit('close')
  await nextTick()
  void modalAlert({
    title: 'Your password is changed',
    message: isOnlyHere
      ? 'You are still signed in here, and signed out everywhere else.'
      : 'But Scamper could not sign you out on other computers. To do that, change your ' +
        'password once more.',
  })
}
</script>

<template>
  <AppModal open title="Change your password" @dismiss="emit('close')">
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
      <button type="button" class="modal-button" @click="emit('close')">Cancel</button>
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
