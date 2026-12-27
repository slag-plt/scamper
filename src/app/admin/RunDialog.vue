<script setup lang="ts">
/**
 * Does something to one account after the other, and shows how it went, with the new
 * passwords (#920). Those are nowhere else, so it does not close before they are kept.
 */
import { computed, nextTick, onMounted, onUnmounted, ref } from 'vue'

import { RefusedError } from '../../fs/server-admin'
import { isUnreachable } from '../../fs/unreachable'
import { messageOf } from '../shared/use-fresh'
import AppModal from '../web/components/AppModal.vue'
import { modalConfirm } from '../web/composables/use-modals'
import type { Turns } from '../web/turns'
import { tableOf } from './people'
import { counted, type Run } from './run'

const props = defineProps<{ run: Run; turns: Turns }>()

const emit = defineEmits<{
  /** One of them did not work, which can be since one may not do that any more. */
  failed: []
  close: []
}>()

type Outcome =
  | { is: 'done'; password: string | null }
  | { is: 'failed'; why: string; isUnknown: boolean }

/** How it went for each, or null as long as it is not tried. */
const outcomes = ref<(Outcome | null)[]>(props.run.steps.map(() => null))
const isRunning = ref(false)
/** Whether every password that is shown was copied or downloaded. */
const isKept = ref(true)
/** What was just done with the passwords. */
const status = ref('')

const rows = computed(() => props.run.steps.map(({ person }, i) =>
  ({ ...person, outcome: outcomes.value[i] })))
const withPassword = computed(() => rows.value.flatMap(({ name, email, outcome }) =>
  outcome?.is === 'done' && outcome.password !== null
    ? [{ name, email, password: outcome.password }]
    : []))

const total = props.run.steps.length
const doneCount = computed(() => outcomes.value.filter((each) => each?.is === 'done').length)
const isDone = computed(() => doneCount.value === total)
const done = computed(() => props.run.done(isDone.value
  ? counted(total, 'account')
  : `${doneCount.value} of ${counted(total, 'account')}`))

/** Set once this is gone, since whoever is here may not see any of it any more. */
let isOver = false

/**
 * Does it for all of those for whom it is not done. If the server refuses one, the others
 * are next; if it does not answer, they are left for another try.
 */
async function go() {
  isRunning.value = true
  status.value = ''
  await props.turns.take(async () => {
    for (const [i, { act }] of props.run.steps.entries()) {
      const before = outcomes.value[i]
      if (before?.is === 'done') continue
      const wasUnknown = before?.isUnknown === true
      try {
        const password = await act(wasUnknown)
        outcomes.value[i] = { is: 'done', password }
        if (password !== null) isKept.value = false
      } catch (e) {
        const isRefused = e instanceof RefusedError
        outcomes.value[i] = {
          is: 'failed',
          why: isUnreachable(e) ? props.run.unknown : messageOf(e),
          isUnknown: !isRefused || wasUnknown,
        }
        emit('failed')
        if (!isRefused) break
      }
      if (isOver) return
    }
  })
  isRunning.value = false
  await nextTick()
  // Its buttons were off until now.
  if (!document.activeElement?.matches('button')) footer.value?.querySelector('button')?.focus()
  const problem = scroller.value?.querySelector('.problem')?.closest('tr')
  if (scroller.value && problem) scroller.value.scrollTop = problem.offsetTop
}

const footer = ref<HTMLElement | null>(null)
const scroller = ref<HTMLElement | null>(null)

/** Has the browser ask before it leaves the page, and the passwords with it. */
function onLeaving(event: BeforeUnloadEvent) {
  if (isRunning.value || !isKept.value) event.preventDefault()
}

onMounted(() => {
  window.addEventListener('beforeunload', onLeaving)
  void go()
})
onUnmounted(() => {
  isOver = true
  window.removeEventListener('beforeunload', onLeaving)
})

async function copy() {
  // Or it is not read out if they were copied before.
  status.value = ''
  try {
    await navigator.clipboard.writeText(tableOf(withPassword.value, '\t'))
    isKept.value = true
    status.value = 'Copied, as a table for a spreadsheet.'
  } catch {
    status.value = 'Your browser did not let Scamper copy them. Download them instead.'
  }
}

/** How long a browser may take to begin with a download. */
const DOWNLOAD_MS = 10_000

function download() {
  // The mark at the start has Excel read it as UTF-8.
  const file = new Blob([`\uFEFF${tableOf(withPassword.value, ',')}`], { type: 'text/csv' })
  const link = document.createElement('a')
  link.href = URL.createObjectURL(file)
  link.download = 'scamper-passwords.csv'
  link.click()
  setTimeout(() => { URL.revokeObjectURL(link.href) }, DOWNLOAD_MS)
  isKept.value = true
  status.value = 'Downloaded as scamper-passwords.csv.'
}

async function close() {
  const isWanted = isKept.value || await modalConfirm({
    title: 'Close without the passwords?',
    message:
      'You have not copied or downloaded them, and nobody can see them again. You would have ' +
      'to reset them.',
    confirmLabel: 'Close',
    cancelLabel: 'Go Back',
    danger: true,
    startsAtCancel: true,
  })
  if (isWanted) emit('close')
}

/** @returns what to say of this if one cannot go on, or nothing if there is no need */
function report(): string {
  if (doneCount.value === 0 || (isDone.value && isKept.value)) return ''
  const passwords = withPassword.value.length === 0
    ? '' : ' If you did not keep the passwords, reset them to get new ones.'
  return `You were interrupted. ${done.value}${passwords}`
}

defineExpose({ report })
</script>

<template>
  <AppModal open wide :title="run.title" :dismissable="!isRunning && isKept" @dismiss="emit('close')">
    <p class="explain">
      <span role="status">{{ isRunning ? `${run.title}…` : done }}</span>
      <!-- Not in there, or a screen reader would count along. -->
      {{ isRunning ? `${doneCount} of ${total}` : '' }}
    </p>
    <progress
      :class="{ over: !isRunning }"
      :value="doneCount"
      :max="total"
      :aria-label="run.title"
    ></progress>

    <!-- With the focus, the arrow keys scroll it. -->
    <div ref="scroller" class="scroller" tabindex="0" role="region" aria-label="How it went for each">
      <table>
        <thead>
          <tr>
            <th scope="col">Account</th>
            <th scope="col">{{ withPassword.length > 0 ? 'New password' : 'Result' }}</th>
          </tr>
        </thead>
        <tbody>
          <tr v-for="{ name, email, outcome } in rows" :key="email">
            <td>
              {{ name }}
              <div class="note">{{ email }}</div>
            </td>
            <td :class="{ problem: outcome?.is === 'failed' }">
              <template v-if="outcome?.is === 'failed'">{{ outcome.why }}</template>
              <code v-else-if="outcome !== null && outcome.password !== null">{{
                outcome.password
              }}</code>
              <template v-else-if="outcome !== null">Done</template>
              <span v-else class="note">{{ isRunning ? '…' : 'Not done' }}</span>
            </td>
          </tr>
        </tbody>
      </table>
    </div>

    <p v-if="withPassword.length > 0" class="explain">
      Scamper shows these passwords only now. Copy or download them, and give each to the
      person it is for.
    </p>
    <p v-if="withPassword.length > 0" class="status" role="status">{{ status }}</p>

    <template #footer>
      <div ref="footer" class="buttons">
        <template v-if="withPassword.length > 0">
          <button type="button" class="modal-button" :disabled="isRunning" @click="copy">
            Copy
          </button>
          <button type="button" class="modal-button" :disabled="isRunning" @click="download">
            Download CSV
          </button>
        </template>
        <button
          v-if="!isDone"
          type="button"
          class="modal-button"
          :disabled="isRunning"
          @click="go"
        >
          Try Again
        </button>
        <button
          type="button"
          class="modal-button modal-button--primary"
          :disabled="isRunning"
          @click="close"
        >
          Done
        </button>
      </div>
    </template>
  </AppModal>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped>
.explain {
  max-width: 32rem;
}

progress {
  width: 100%;
}

/* Its place is kept, so that the table does not move. */
.over {
  visibility: hidden;
}

.scroller {
  max-height: 45vh;
  overflow-y: auto;
}

table {
  width: 32rem;
  max-width: 100%;
  border-collapse: collapse;
  font-size: 0.9rem;
}

th,
td {
  padding: 0.4rem 0.5rem;
  text-align: left;
  vertical-align: top;
  border-bottom: 1px solid var(--border-muted);
  overflow-wrap: anywhere;
}

td:first-child {
  width: 50%;
}

code {
  font-family: var(--font-mono);
  white-space: nowrap;
}

.problem {
  background: var(--test-error-bg);
}

.buttons {
  display: flex;
  flex-wrap: wrap;
  justify-content: flex-end;
  gap: 0.5rem;
}
</style>
