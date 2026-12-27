<script setup lang="ts">
/** Accounts (#920), in the order of the column whose heading was clicked last. */
import { computed, ref } from 'vue'

import type { AccountEntry } from '../../fs/admin'
import { formatSize } from '../files/entries'
import { howLongAgo } from '../shared/how-long-ago'
import { rolesOf, sorted, type Column } from './account-list'

const props = defineProps<{
  accounts: AccountEntry[]
  /** When they were asked for, which the times are from. */
  now: Date
}>()

const HEADINGS: Record<Column, string> = {
  name: 'Name',
  email: 'Address',
  roles: 'Role',
  signedInAt: 'Last signed in',
  files: 'Files',
}

const column = ref<Column>('name')
const isReversed = ref(false)
const rows = computed(() => sorted(props.accounts, column.value, isReversed.value))

/** Sorts by a column, or the other way round if it is sorted by that. */
function sortBy(wanted: Column) {
  isReversed.value = column.value === wanted && !isReversed.value
  column.value = wanted
}

const orderOf = (each: Column) => {
  if (each !== column.value) return undefined
  return isReversed.value ? 'descending' : 'ascending'
}
</script>

<template>
  <table>
    <thead>
      <tr>
        <th
          v-for="(heading, each) in HEADINGS"
          :key="each"
          scope="col"
          :class="each"
          :aria-sort="orderOf(each)"
        >
          <button type="button" class="sort" @click="sortBy(each)">
            {{ heading }}
            <span
              v-if="each === column"
              class="fa-solid"
              :class="isReversed ? 'fa-caret-down' : 'fa-caret-up'"
              aria-hidden="true"
            ></span>
          </button>
        </th>
      </tr>
    </thead>
    <tbody>
      <tr v-for="account in rows" :key="account.id">
        <td class="name">{{ account.name }}</td>
        <td class="email">{{ account.email }}</td>
        <td class="aside roles">{{ rolesOf(account) }}</td>
        <td class="aside">
          <time
            v-if="account.signedInAt !== null"
            :datetime="account.signedInAt"
            :title="new Date(account.signedInAt).toLocaleString()"
          >{{ howLongAgo(new Date(account.signedInAt), now) }}</time>
          <template v-else>{{ account.isUnused ? 'never' : 'not known' }}</template>
        </td>
        <td class="aside files">
          {{ account.files }}
          <template v-if="account.files > 0">({{ formatSize(account.bytes) }})</template>
        </td>
      </tr>
    </tbody>
  </table>
</template>

<style scoped src="../shared/page.css"></style>
<style scoped src="../shared/table.css"></style>
<style scoped>
.sort {
  padding: 0;
  font: inherit;
  color: inherit;
  text-align: start;
  background: none;
  border: none;
  cursor: pointer;
}

.sort:hover {
  text-decoration: underline;
}

.email {
  width: 30%;
  overflow-wrap: anywhere;
}

.roles {
  width: 8rem;
}

.signedInAt,
.files {
  width: 9rem;
}

@media (max-width: 50rem) {
  .roles,
  .files {
    display: none;
  }

  .email {
    width: 40%;
  }
}

@media (max-width: 40rem) {
  .signedInAt {
    width: 6.5rem;
  }
}
</style>
