<script setup lang="ts">
/** What an entry of the log says (#920). Names can be anything, and are only ever text. */
import { computed } from 'vue'

import type { LogEntry, LogPerson } from '../../fs/admin'
import { adminPageWith } from '../web/page-project'
import { sentenceOf } from './sentences'

const props = defineProps<{
  entry: LogEntry
  /** The names that several people have, whom only the address tells apart. */
  sharedNames: ReadonlySet<string>
}>()

const pieces = computed(() => sentenceOf(props.entry))

const textOf = ({ name, email }: LogPerson) =>
  props.sharedNames.has(name) ? `${name} (${email})` : name
</script>

<!-- Without spaces of its own, as those are in the pieces. A name that is written from right
     to left does not turn the rest around. -->
<template>
  <p>
    <template v-for="(piece, i) in pieces" :key="i"
      ><template v-if="typeof piece === 'string'">{{ piece }}</template
      ><b v-else-if="'called' in piece"><bdi>{{ piece.called }}</bdi></b
      ><a v-else :href="adminPageWith(piece.id)" :title="piece.email"
        ><bdi>{{ textOf(piece) }}</bdi></a
      ></template
    >
  </p>
</template>

<style scoped>
p {
  margin: 0;
  overflow-wrap: anywhere;
}

b {
  font-weight: 600;
}
</style>
