<script setup lang="ts">
/** Says who has one of the student's projects, and changes that (#903). */
import { computed, nextTick, onMounted, ref, watch } from 'vue'
import type { Access, ProjectEntry, Sharing } from '../../../fs/projects'
import type { ServerProjects } from '../../../fs/server-projects'
import { allInWords } from '../in-words'
import { shareLink } from '../share-link'
import AppModal from './AppModal.vue'

// Not events, which Vue drops once the dialog is closed: a request can still fail then.
const props = defineProps<{
  project: Pick<ProjectEntry, 'id' | 'name' | 'lab'>
  projects: ServerProjects
  /** Called when who has it may be different. */
  onChange: () => void
  /** Called when something could not be done, for the reason `error`. */
  onProblem: (error: unknown) => void
}>()

const emit = defineEmits<{ close: [] }>()

const LINKS: { access: Access; title: string }[] = [
  { access: 'edit', title: 'Link to edit' },
  { access: 'view', title: 'Link to view' },
]
const ALLOWED: Record<Access, string> = { edit: 'can edit', view: 'can view' }

const sharing = ref<Sharing | null>(null)
const isBusy = ref(false)
/** What was just done, for the line that a screen reader reads out. */
const status = ref('')
const doneButton = ref<HTMLButtonElement | null>(null)

const isShared = computed(() => {
  const { links = {}, members = [] } = sharing.value ?? {}
  return Object.keys(links).length + members.length > 0
})

/**
 * Shows who has the project after `change`. The button that asked for it is often gone
 * then, and the focus goes to what is in its group instead.
 */
async function apply(change: Promise<Sharing>, done = '') {
  const group = document.activeElement?.closest('[role=group]')
  isBusy.value = true
  status.value = ''
  try {
    sharing.value = await change
    status.value = done
    if (done !== '') props.onChange()
  } catch (e) {
    props.onProblem(e)
    if (sharing.value !== null) status.value = 'That did not work.'
    // Then there is nothing to show.
    else emit('close')
  } finally {
    isBusy.value = false
  }
  if (done === '') return
  await nextTick()
  if (document.activeElement !== document.body) return
  const next = group?.querySelector<HTMLElement>('input, button') ?? doneButton.value
  next?.focus()
}

onMounted(() => apply(props.projects.sharingOf(props.project.id)))

// The page has asked for the project again, perhaps since someone has followed a link.
watch(() => props.project, async ({ id }) => {
  const before = sharing.value
  const now = await props.projects.sharingOf(id).catch(() => before)
  // Unless something was changed here meanwhile, which has a newer answer.
  if (sharing.value === before) sharing.value = now
})

async function copyLink(link: string) {
  // Or it is not read out if the last one was copied too.
  status.value = ''
  try {
    await navigator.clipboard.writeText(link)
    status.value = 'The link is copied.'
  } catch {
    status.value = 'Your browser did not let Scamper copy the link. Select it to copy it.'
  }
}

function selectAll(event: FocusEvent) {
  (event.target as HTMLInputElement).select()
}
</script>

<template>
  <AppModal open :title="`Share ${project.name}`" @dismiss="emit('close')">
    <p class="explain">
      Whoever follows a link and signs in has this project too, with all the files in it.
      You see each other's changes as you type.
    </p>

    <div
      v-for="{ access, title } in LINKS"
      :key="access"
      class="link"
      role="group"
      :aria-label="title"
    >
      <h3>{{ title }}</h3>
      <div v-if="sharing?.links[access] !== undefined" class="row">
        <input
          type="text"
          class="text-input address"
          readonly
          :aria-label="title"
          :value="shareLink(sharing.links[access])"
          @focus="selectAll"
        />
        <button
          type="button"
          class="modal-button"
          @click="copyLink(shareLink(sharing.links[access]))"
        >
          Copy
        </button>
        <button
          type="button"
          class="modal-button"
          :disabled="isBusy"
          @click="apply(projects.removeLink(project.id, access), 'The link has ended.')"
        >
          End link
        </button>
      </div>
      <button
        v-else
        type="button"
        class="modal-button"
        :disabled="isBusy || sharing === null"
        @click="apply(projects.addLink(project.id, access), 'The link is ready.')"
      >
        Create link
      </button>
    </div>

    <div role="group" aria-label="Who has it">
      <h3>Who has it</h3>
      <p v-if="sharing === null" class="note">Loading…</p>
      <p v-else-if="sharing.members.length === 0" class="note">Nobody but you yet.</p>
      <template v-else>
        <ul class="members" role="list">
          <li v-for="{ id, name, access } in sharing.members" :key="id" class="row">
            <span class="member">{{ name }} <span class="note">{{ ALLOWED[access] }}</span></span>
            <button
              type="button"
              class="modal-button"
              :aria-label="`Remove ${name}`"
              :disabled="isBusy"
              @click="
                apply(projects.removeMember(project.id, id), `${name} does not have it by a link any more.`)
              "
            >
              Remove
            </button>
          </li>
        </ul>
        <p class="note">
          Removing someone ends the links too, since they know them. Everyone else keeps the
          project.
        </p>
      </template>
      <p v-if="project.lab" class="note lab">
        This project is part of {{ project.lab.name }}.
        <template v-if="project.lab.instructors.length > 0">
          Its instructors can see and edit it without a link:
          {{ allInWords(project.lab.instructors) }}.
        </template>
        <template v-else>No instructor can see it now.</template>
      </p>
    </div>

    <p class="status" role="status">{{ status }}</p>

    <template #footer>
      <button
        type="button"
        class="modal-button modal-button--danger"
        :disabled="isBusy || !isShared"
        @click="apply(projects.stopSharing(project.id), 'Nobody has it by a link any more.')"
      >
        Stop sharing
      </button>
      <button
        ref="doneButton"
        type="button"
        class="modal-button modal-button--primary"
        @click="emit('close')"
      >
        Done
      </button>
    </template>
  </AppModal>
</template>

<style scoped>
.explain,
.note,
.status {
  margin: 0;
  font-size: 0.9rem;
}

.note {
  opacity: 0.8;
}

.lab {
  margin-top: 0.4rem;
}

/* Its place is kept, so that the buttons do not move as it says something. */
.status {
  min-height: 1.4em;
}

h3 {
  margin: 0 0 0.3rem;
  font-size: 0.95rem;
  font-weight: 600;
}

.row {
  display: flex;
  align-items: center;
  gap: 0.5rem;
}

.address {
  flex: 1;
  min-width: 0;
}

.members {
  display: flex;
  flex-direction: column;
  gap: 0.4rem;
  max-height: 12rem;
  margin: 0 0 0.4rem;
  padding: 0;
  overflow-y: auto;
  list-style: none;
}

.member {
  flex: 1;
  min-width: 0;
  overflow-wrap: anywhere;
}

.modal-button {
  flex-shrink: 0;
  padding: 0.4rem 0.9rem;
  border: 1px solid var(--border);
  border-radius: 6px;
  background-color: var(--surface);
  color: var(--fg);
  font: inherit;
  cursor: pointer;
}

.modal-button:hover:not(:disabled, .modal-button--primary) {
  background-color: var(--surface-hover);
}

.modal-button:disabled {
  opacity: 0.5;
  cursor: default;
}

.modal-button--danger {
  margin-right: auto;
  color: var(--danger);
}

.modal-button--primary {
  border-color: var(--accent);
  background-color: var(--accent);
  color: var(--accent-fg);
}
</style>
