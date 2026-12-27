<script setup lang="ts">
/** What people did with sharing, labs and accounts (#920), the newest first. */
import { computed, nextTick, reactive, ref, shallowRef, watch } from 'vue'

import type { AccountEntry, LogPart, LogQuery } from '../../fs/admin'
import { clockOf, daysOf } from '../web/days'
import { sorted } from './account-list'
import { logPageWith, logViewInAddress, PERIODS, queryFor, renewed } from './log-view'
import LogEntryText from './LogEntryText.vue'
import { GROUPS } from './sentences'

const props = defineProps<{
  accounts: AccountEntry[]
  /** When they were asked for, which is also when to ask for the newest entries again. */
  now: Date
  /** @returns what the server has, or undefined for someone who may not see it */
  ask: (query: LogQuery) => Promise<LogPart | undefined>
  /** Does something that asks the server, and says so if that does not work. */
  attempt: (action: () => Promise<void>) => Promise<void>
}>()

const view = reactive(logViewInAddress())
const log = shallowRef<LogPart | null>(null)
/** Whether what one has asked for last did not come. */
const hasFailed = ref(false)

const people = computed(() => sorted(props.accounts, 'name', false))
const isKnown = computed(() =>
  view.person === '' || props.accounts.some(({ id }) => id === view.person))
const sharedNames = computed(() => {
  const names = props.accounts.map(({ name }) => name)
  return new Set(names.filter((name, i) => names.indexOf(name) !== i))
})

const days = computed(() => {
  const entries = log.value?.entries ?? []
  return daysOf(entries.map(({ at }) => at), props.now)
    .map(({ name, indices }) => ({ name, entries: indices.map((i) => entries[i]) }))
})

const count = computed(() => {
  if (log.value === null) return hasFailed.value ? '' : 'Loading…'
  const { entries, hasMore } = log.value
  if (entries.length === 0) return 'Nothing found.'
  if (entries.length === 1) return '1 entry'
  return `${hasMore ? 'The newest ' : ''}${entries.length.toString()} entries`
})

/** Asks for entries, and has `show` show them unless one has chosen others meanwhile. */
async function load(query: LogQuery, show: (found: LogPart) => void) {
  const address = logPageWith(view)
  hasFailed.value = false
  await props.attempt(async () => {
    const found = await props.ask(query)
    if (found !== undefined && address === logPageWith(view)) show(found)
  })
}

/** Counts how often the newest were asked for. Only the last answer to that is shown. */
let last = 0

async function loadNewest() {
  const number = ++last
  await load(queryFor(view, props.now), (found) => {
    if (number === last) log.value = log.value === null ? found : renewed(log.value, found)
  })
  if (number === last) hasFailed.value = log.value === null
}

const more = ref<HTMLElement | null>(null)
const end = ref<HTMLElement | null>(null)

async function loadOlder() {
  const before = log.value?.entries.at(-1)
  if (before === undefined) return
  // Whatever else was asked for can have changed that by the time that these are here.
  const isLast = () => log.value?.entries.at(-1)?.id === before.id
  await load({ ...queryFor(view, props.now), before }, ({ entries, hasMore }) => {
    if (log.value === null || !isLast()) return
    const hasFocus = document.activeElement === more.value
    log.value = { entries: [...log.value.entries, ...entries], hasMore }
    // The button is gone if there are no more.
    if (hasFocus) void nextTick(() => end.value?.focus({ preventScroll: true }))
  })
  hasFailed.value = isLast()
}

watch(() => props.now, loadNewest, { immediate: true })
watch(view, () => {
  window.history.replaceState(window.history.state, '', logPageWith(view))
  log.value = null
  void loadNewest()
})
</script>

<template>
  <div class="title-row">
    <h1>Log</h1>
    <select v-model="view.about" class="text-input" aria-label="About what">
      <option value="">Everything</option>
      <option v-for="group in GROUPS" :key="group">{{ group }}</option>
    </select>
    <select v-model="view.person" class="text-input person" aria-label="By or about whom">
      <option value="">Anyone</option>
      <option v-if="!isKnown" :value="view.person">Someone who has no account</option>
      <option v-for="{ id, name, email } in people" :key="id" :value="id">
        {{ name }} ({{ email }})
      </option>
    </select>
    <select v-model="view.days" class="text-input" aria-label="Since when">
      <option v-for="[period, name] in PERIODS" :key="period" :value="period">{{ name }}</option>
    </select>
  </div>

  <p class="aside" role="status">{{ count }}</p>

  <template v-if="log !== null">
    <section v-for="day in days" :key="day.name">
      <h2>{{ day.name }}</h2>
      <ul>
        <li v-for="entry in day.entries" :key="entry.id">
          <time class="aside" :datetime="entry.at">{{ clockOf(entry.at) }}</time>
          <LogEntryText :entry="entry" :shared-names="sharedNames" />
        </li>
      </ul>
    </section>

    <p v-if="log.hasMore">
      <button ref="more" type="button" class="modal-button" @click="loadOlder">Show Older</button>
      <span v-if="hasFailed" class="failed" role="alert">That did not work. Try again.</span>
    </p>
    <p v-else-if="log.entries.length > 0" ref="end" class="aside" tabindex="-1">
      That is all. Entries are kept for a year.
    </p>
  </template>
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped src="../shared/page.css"></style>
<style scoped>
/* Or a long name would make the page wider than a phone. */
.person {
  min-width: 0;
  max-width: min(20rem, 100%);
}

h2 {
  margin: var(--space-2xl) 0 var(--space-md);
  font-size: 1rem;
}

ul {
  margin: 0;
  padding: 0;
  list-style: none;
}

li {
  display: grid;
  grid-template-columns: 5rem 1fr;
  gap: var(--space-md);
  padding: var(--space-md) 0;
  border-top: 1px solid var(--border-muted);
  line-height: var(--leading-normal);
}

.failed {
  margin-inline-start: var(--space-md);
}
</style>
