<script setup lang="ts">
/** Says who else runs a lab, and changes that (#904). */
import { nextTick, onMounted, ref } from 'vue'
import type { Instructor, LabEntry } from '../../fs/labs'
import type { ServerLabs } from '../../fs/server-labs'
import { messageOf } from '../shared/use-fresh'
import AppModal from '../web/components/AppModal.vue'

// Not an event, which Vue drops once the dialog is closed: a request can still fail then.
const props = defineProps<{
  lab: LabEntry
  labs: ServerLabs
  /** Called when who runs it cannot be told, for the reason `error`. */
  onProblem: (error: unknown) => void
}>()

const emit = defineEmits<{ close: [] }>()

const staff = ref<Instructor[] | null>(null)
const email = ref('')
const isBusy = ref(false)
/** What was just done, or why it was not, for the line that a screen reader reads out. */
const status = ref('')
const emailInput = ref<HTMLInputElement | null>(null)

async function load() {
  const found = await props.labs.describe(props.lab.id)
  if (found === undefined) throw new Error('This lab is not here any more.')
  staff.value = found.staff
}

/** Shows who runs it now, or nothing at all rather than what may be wrong. */
const show = () => load().catch((e: unknown) => {
  props.onProblem(e)
  emit('close')
})

onMounted(show)

/** Does `action`, and says how it went. The button for it may be gone afterwards. */
async function change(action: () => Promise<string>) {
  isBusy.value = true
  status.value = ''
  try {
    status.value = await action()
  } catch (e) {
    status.value = messageOf(e)
    // The server can have done it all the same, if only its answer was lost.
    await show()
  } finally {
    isBusy.value = false
  }
  await nextTick()
  if (document.activeElement === document.body) emailInput.value?.focus()
}

const add = () => change(async () => {
  const address = email.value.trim()
  staff.value = await props.labs.addStaff(props.lab.id, address)
  email.value = ''
  return `${address} runs the lab with you now.`
})

const remove = ({ id, name }: Instructor) => change(async () => {
  await props.labs.removeStaff(props.lab.id, id)
  staff.value = (staff.value ?? []).filter((other) => other.id !== id)
  return `${name} does not run the lab any more.`
})
</script>

<template>
  <AppModal open :title="`Instructors of ${lab.name}`" @dismiss="emit('close')">
    <p class="explain">
      Those whom you add see and edit the projects of this lab, as you do. Its students are
      told their names. Only you can change the lab.
    </p>

    <p v-if="staff === null" class="note">Loading…</p>
    <p v-else-if="staff.length === 0" class="note">Nobody but you yet.</p>
    <ul v-else class="staff" role="list" aria-label="Who else runs it">
      <li v-for="person in staff" :key="person.id" class="row">
        <span class="person">{{ person.name }}</span>
        <button
          type="button"
          class="modal-button"
          :aria-label="`Remove ${person.name}`"
          :disabled="isBusy"
          @click="remove(person)"
        >Remove</button>
      </li>
    </ul>

    <form class="row" @submit.prevent="add">
      <input
        ref="emailInput"
        v-model="email"
        type="email"
        class="text-input email"
        required
        aria-label="Email address of an instructor"
        placeholder="Email address of an instructor"
      />
      <button type="submit" class="modal-button" :disabled="isBusy || staff === null">Add</button>
    </form>
    <p class="status" role="status">{{ status }}</p>

    <template #footer>
      <button type="button" class="modal-button modal-button--primary" @click="emit('close')">
        Done
      </button>
    </template>
  </AppModal>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped>
.staff {
  max-height: 12rem;
  margin: 0;
  padding: 0;
  overflow-y: auto;
  list-style: none;
}

.staff .row {
  margin-bottom: 0.4rem;
}

.person,
.email {
  flex: 1;
  min-width: 0;
  overflow-wrap: anywhere;
}
</style>
