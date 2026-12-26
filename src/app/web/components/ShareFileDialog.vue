<script setup lang="ts">
/** Asks how a file of Scratch, which is not for sharing, becomes a project (#903). */
import { computed, ref, useId } from 'vue'
import { baseName } from '../../../fs/fs'
import type { FilesToShare } from '../files-to-share'
import { problemWithProjectName } from '../project-name'
import AppModal from './AppModal.vue'

const props = defineProps<{ filename: string; files: FilesToShare; isBusy: boolean }>()

const emit = defineEmits<{
  close: []
  /** To make the project `name` of the file, with copies of `names`. */
  share: [name: string, names: string[]]
}>()

const base = computed(() => baseName(props.filename))
const name = ref(base.value.replace(/\.[^.]+$/, ''))
const problem = ref<string | null>(null)
const chosen = ref(props.files.others.filter(({ isNamed }) => isNamed).map((file) => file.name))
const fieldId = useId()

/** @returns what `file` is called from the folder of the one that moves */
const shortName = (file: string) => file.slice(props.filename.length - base.value.length)

function submit() {
  const trimmed = name.value.trim()
  problem.value = problemWithProjectName(trimmed)
  if (problem.value === null) emit('share', trimmed, [...props.files.imported, ...chosen.value])
}
</script>

<template>
  <AppModal open :title="`Share ${base}`" :dismissable="!isBusy" @dismiss="emit('close')">
    <p>
      Scratch is only for you, so {{ base }} moves out of it into a new project, with its
      earlier versions. Then you can share that.
    </p>
    <form :id="`${fieldId}-form`" class="fields" @submit.prevent="submit">
      <label :for="fieldId">Name of the project</label>
      <!-- eslint-disable-next-line vuejs-accessibility/no-autofocus -->
      <input :id="fieldId" v-model="name" type="text" class="text-input" autofocus />
      <p v-if="problem !== null" class="problem" role="alert">{{ problem }}</p>

      <p v-if="files.imported.length > 0">
        It gets copies of what {{ base }} imports:
        <span class="names">{{ files.imported.map(shortName).join(', ') }}</span>
      </p>
      <fieldset v-if="files.others.length > 0">
        <legend>Copy these too, if {{ base }} needs them</legend>
        <label v-for="file in files.others" :key="file.name" class="other">
          <input v-model="chosen" type="checkbox" :value="file.name" />
          {{ shortName(file.name) }}
        </label>
      </fieldset>
    </form>

    <template #footer>
      <button type="button" class="modal-button" :disabled="isBusy" @click="emit('close')">
        Cancel
      </button>
      <button
        type="submit"
        class="modal-button modal-button--primary"
        :form="`${fieldId}-form`"
        :disabled="isBusy"
      >
        {{ isBusy ? 'Moving…' : 'Move and Share…' }}
      </button>
    </template>
  </AppModal>
</template>

<style scoped>
p {
  margin: 0;
  font-size: 0.9rem;
}

.fields {
  display: flex;
  flex-direction: column;
  gap: 0.6rem;
}

.text-input {
  box-sizing: border-box;
  width: 100%;
}

.names {
  font-family: var(--font-mono);
  overflow-wrap: anywhere;
}

.problem {
  color: var(--danger);
}

fieldset {
  max-height: 12rem;
  margin: 0;
  padding: 0.4rem 0.7rem;
  border: 1px solid var(--border);
  border-radius: 6px;
  overflow-y: auto;
}

legend {
  font-size: 0.9rem;
}

.other {
  display: flex;
  gap: 0.4rem;
  overflow-wrap: anywhere;
}

.modal-button {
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

.modal-button--primary {
  border-color: var(--accent);
  background-color: var(--accent);
  color: var(--accent-fg);
}
</style>
