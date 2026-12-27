<script setup lang="ts">
/** Looks at what a group of a lab does, without them knowing (#904). */
import { computed, nextTick, ref, watch } from 'vue'

import { extensionOf } from '../../fs/fs'
import type { Group } from '../../fs/labs'
import { howLongAgo } from '../shared/how-long-ago'
import AppModal from '../web/components/AppModal.vue'
import PeopleHere from '../web/components/PeopleHere.vue'
import { ideWith } from '../web/page-project'
import PreviewedText from './PreviewedText.vue'
import { addressesOf, peopleOf } from './quiet'
import { usePreviewedFile } from './use-previewed-file'
import type { LabChannel } from './use-watched-file'

const props = defineProps<{
  labName: string
  group: Group
  /** When it was asked for, which the time of the last edit is from. */
  now: Date
  channel: LabChannel
  /** Whether files can be watched, rather than looked at as they are saved. */
  isLive: boolean
  /** Whether what it shows may be out of date. */
  isStale: boolean
}>()

const emit = defineEmits<{ close: [] }>()

const { names, chosen, file, note, choose } =
  usePreviewedFile(() => props.group, () => props.isLive, props.channel)

const lastEdit = computed(() => {
  if (props.isStale) return 'Not up to date. Scamper keeps trying.'
  const { editedAt } = props.group
  return editedAt === null
    ? 'No edits yet'
    : `Last edit ${howLongAgo(new Date(editedAt), props.now)}`
})

/** Each has an editor of its own, but not a file for each name that it is given. */
const editorKey = computed(() => file.value === null
  ? null
  : `${file.value.text.doc?.guid} ${extensionOf(file.value.name.value)}`)

const pane = ref<HTMLElement | null>(null)
const shown = ref<{ focus: () => void } | null>(null)
// Another editor has the focus if the one before had it, or the empty pane, but does not
// take it from anything else.
watch(editorKey, async () => {
  if (!pane.value?.contains(document.activeElement)) return
  await nextTick()
  ;(shown.value ?? pane.value).focus()
})
</script>

<template>
  <AppModal open wide :title="`${peopleOf(group)} · ${labName}`" @dismiss="emit('close')">
    <p class="addresses">{{ addressesOf(group) }}</p>
    <div class="about">
      <span>{{ lastEdit }}</span>
      <PeopleHere :people="file?.people.value ?? []" />
    </div>
    <div class="panes">
      <ul class="files" role="list" aria-label="Files">
        <li v-for="name in names" :key="name">
          <button
            type="button"
            class="file"
            :aria-current="name === chosen ? 'true' : undefined"
            @click="choose(name)"
          >{{ name }}</button>
        </li>
      </ul>
      <!-- The focus begins here. On Open to Edit, pressing Enter twice on a tile would have
        the group see who looks. -->
      <div ref="pane" class="pane" tabindex="-1" autofocus>
        <PreviewedText
          v-if="file !== null"
          ref="shown"
          :key="editorKey ?? ''"
          :file="file"
          :place="group.place"
        />
        <p v-else class="note" role="status">{{ note }}</p>
      </div>
    </div>
    <p class="explain">
      They are not told that you are looking. If you open it to edit, whoever has the same
      file open sees your name.
    </p>

    <template #footer>
      <a
        class="modal-button modal-button--primary"
        :href="ideWith(group.id, chosen)"
        target="_blank"
      >Open to Edit</a>
      <button type="button" class="modal-button" @click="emit('close')">Close</button>
    </template>
  </AppModal>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped>
.addresses {
  margin: 0;
  font-size: var(--text-md);
  overflow-wrap: anywhere;
}

.about {
  display: flex;
  flex-wrap: wrap;
  align-items: center;
  gap: var(--space-md);
  min-height: 1.5rem;
  font-size: var(--text-md);
}

.panes {
  display: flex;
  gap: var(--space-lg);
  width: min(70rem, 78vw);
  height: min(34rem, 60vh);
}

.files {
  flex: 0 0 12rem;
  margin: 0;
  padding: 0;
  overflow-y: auto;
  list-style: none;
  border: 1px solid var(--border-muted);
  border-radius: var(--radius-md);
}

.file {
  width: 100%;
  padding: var(--space-sm) var(--space-md);
  font: inherit;
  font-size: var(--text-md);
  color: inherit;
  text-align: start;
  overflow-wrap: anywhere;
  background: none;
  border: none;
  cursor: pointer;
}

.file:hover {
  background: var(--surface-hover);
}

.file[aria-current] {
  font-weight: 600;
  color: var(--selected-fg);
  background: var(--selected-bg);
}

.pane {
  display: flex;
  flex: 1;
  min-width: 0;
  min-height: 0;
}

a.modal-button {
  text-decoration: none;
}

@media (max-width: 40rem) {
  .panes {
    flex-direction: column;
    /* Leaves room for the addresses, which take several lines there. */
    height: 45vh;
  }

  .files {
    flex: 0 0 auto;
    max-height: 6rem;
  }
}
</style>
