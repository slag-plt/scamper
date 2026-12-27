<script setup lang="ts">
/** A project of someone, with its files as they are stored (#920), only to look at. */
import { ref } from 'vue'

import type { AccountDetail, AccountProject } from '../../fs/admin'
import type { FS } from '../../fs/fs'
import { howLongAgo } from '../shared/how-long-ago'
import PreviewedFiles from '../shared/PreviewedFiles.vue'
import { usePreviewedFile } from '../shared/use-previewed-file'
import { allInWords } from '../web/in-words'
import type { Downloads } from './use-downloads'
import { labOf, whoElse } from './who-else'

const props = defineProps<{
  account: AccountDetail
  project: AccountProject
  files: Pick<FS, 'getFileList' | 'loadFile'>
  /** When the page asked for the project. */
  now: Date
  downloads: Downloads
}>()

const emit = defineEmits<{ failed: [] }>()

const { names, emptyFolders, chosen, file, note, choose, look } = usePreviewedFile({
  files: () => props.files,
  ifNotText: 'You can download it.',
  onFailure: () => { emit('failed') },
})

const downloadButton = ref<HTMLButtonElement | null>(null)

defineExpose({ focus: () => { downloadButton.value?.focus() }, look })
</script>

<template>
  <h1>{{ project.name }}</h1>

  <ul class="aside" role="list">
    <li>Last change {{ howLongAgo(new Date(project.changedAt), now) }}</li>
    <li v-if="project.members.length > 0">Also has it: {{ whoElse(project) }}</li>
    <li v-if="project.lab">{{ labOf(project) }}</li>
    <li v-if="emptyFolders.length > 0">Folders without files: {{ allInWords(emptyFolders) }}</li>
  </ul>

  <PreviewedFiles
    class="panes"
    :names="names"
    :chosen="chosen"
    :file="file"
    :note="note"
    :place="null"
    @choose="choose"
  />
  <p v-if="chosen !== null && names.includes(chosen)">
    <button
      ref="downloadButton"
      type="button"
      class="modal-button"
      @click="downloads.takeFile(account.id, project.id, chosen)"
    >
      Download {{ chosen }}
    </button>
  </p>

  <p class="aside">
    You see the files as they were when you opened this page or came back to it, and not what
    is typed meanwhile. {{ account.name }} is not told that you look at them, but the server's
    log says that you did.
  </p>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped src="../shared/page.css"></style>
<style scoped>
h1,
p,
ul {
  overflow-wrap: anywhere;
}

ul {
  margin: var(--space-md) 0 var(--space-xl);
  padding: 0;
  list-style: none;
  line-height: var(--leading-normal);
}

.panes {
  height: min(36rem, 70vh);
}
</style>
