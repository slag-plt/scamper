<script setup lang="ts">
/** All accounts (#920), of which one can find some, tick some, and add more. */
import { computed, reactive, ref, watch } from 'vue'

import type { AccountEntry } from '../../fs/admin'
import { found, sorted, type ListView } from './account-list'
import AccountTable from './AccountTable.vue'
import AddAccounts from './AddAccounts.vue'
import { keepInPage, pageState } from './page-state'
import { counted } from './run'
import type { AccountActions } from './use-account-actions'

const props = defineProps<{
  accounts: AccountEntry[]
  /** When they were asked for. */
  now: Date
  actions: AccountActions
}>()

const view = reactive<ListView>({
  search: '',
  audience: 'everyone',
  column: 'name',
  isReversed: false,
  ...pageState().accountList,
})

const shown = computed(() => sorted(
  found(props.accounts, view.search, view.audience), view.column, view.isReversed))

const count = computed(() => {
  const all = props.accounts.length
  if (shown.value.length === 0) return 'Nobody found.'
  const accountsInAll = counted(all, 'account')
  return shown.value.length === all ? accountsInAll : `${shown.value.length} of ${accountsInAll}`
})

const tickedIds = ref<string[]>([])
/** Only those that one sees, so that nothing happens to anyone else. */
const ticked = computed(() => shown.value.filter(({ id }) => tickedIds.value.includes(id)))

// They are done with.
watch(props.actions.run, (run) => { if (run === null) tickedIds.value = [] })

const isAdding = ref(false)
const addButton = ref<HTMLButtonElement | null>(null)

/** Puts the focus on what is always there. */
defineExpose({ focus: () => { addButton.value?.focus() } })
</script>

<template>
  <div class="title-row">
    <h1>Accounts</h1>
    <input
      v-model="view.search"
      type="search"
      class="text-input"
      placeholder="Search…"
      aria-label="Search names and addresses"
    />
    <select v-model="view.audience" class="text-input" aria-label="Whose accounts">
      <option value="everyone">Everyone</option>
      <option value="instructors">Instructors</option>
      <option value="administrators">Administrators</option>
    </select>
    <button ref="addButton" type="button" class="new" @click="isAdding = true">
      Add Accounts…
    </button>
  </div>

  <div class="row above">
    <p class="aside" role="status">
      {{ ticked.length === 0 ? count : `${ticked.length} selected` }}
    </p>
    <template v-if="ticked.length > 0">
      <button type="button" class="modal-button" @click="actions.resetPasswords(ticked)">
        Reset Passwords…
      </button>
      <button type="button" class="modal-button" @click="actions.removeAll(ticked)">
        Delete…
      </button>
    </template>
  </div>

  <AccountTable
    v-if="shown.length > 0"
    v-model:column="view.column"
    v-model:is-reversed="view.isReversed"
    v-model:ticked="tickedIds"
    :accounts="shown"
    :now="now"
    @open="keepInPage({ accountList: { ...view } })"
  />
  <p v-if="shown.some(({ isAdministrator }) => isAdministrator)" class="aside">
    An administrator cannot be selected: only the scripts on the server reset their password,
    or delete their account.
  </p>

  <AddAccounts v-if="isAdding" :actions="actions" @close="isAdding = false" />
</template>

<style scoped src="../shared/dialog.css"></style>
<style scoped src="../shared/page.css"></style>
<style scoped>
/* Its height is kept, so that the table does not move as the buttons come. */
.above {
  flex-wrap: wrap;
  min-height: 2.5rem;
}

.above p {
  margin: 0;
}

/* Or they would need a second line on a phone. */
@media (max-width: 30rem) {
  .above {
    font-size: 0.85rem;
  }

  .above .modal-button {
    padding-inline: 0.4rem;
  }
}
</style>
