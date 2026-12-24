<script setup lang="ts">
import { computed } from 'vue'
import ValueRenderer from '../../../lpm/renderers/vue/ValueRenderer.vue'
import { provideRenderOptions } from '../composables/use-render-options'
import {
  tableOf,
  VALUES_LIMIT_MS,
  type ValuesSnapshot,
} from '../composables/use-values'

/**
 * The Values panel's contents: one row for each time the expression was
 * evaluated, with the arguments of the call it happened in.
 */
const props = defineProps<{
  snapshot: ValuesSnapshot
  /** True once the file has been edited since the values were recorded. */
  isStale: boolean
}>()

const emit = defineEmits<{ chooseExample: [example: number] }>()

provideRenderOptions()

const taken = computed(() =>
  props.snapshot.kind === 'values' ? props.snapshot : null,
)

const table = computed(() =>
  taken.value === null
    ? { columns: [], rows: [] }
    : tableOf(taken.value.rows, taken.value.params, taken.value.expression),
)

/** The renderers for each cell of each row, and for the row's value. */
const programs = computed(() =>
  table.value.rows.map((row) =>
    [...row.cells, row.value].map(() => taken.value?.program?.forAnother()),
  ),
)

/** What ran, as the subject of a sentence. */
const subject = computed(
  () => taken.value?.examples.at(taken.value.example) ?? 'This code',
)

/** What the table alone does not say: why it is empty, short or cut off. */
const notes = computed<string[]>(() => {
  const t = taken.value
  if (t === null) return []
  if (t.end === null) return ['Running…']
  const { end, rows, started } = t
  const said: string[] = []
  if (rows.length > table.value.rows.length) {
    said.push(
      `These are the first ${String(table.value.rows.length)} of ${String(rows.length)} values.`,
    )
  }
  if (rows.length === 0 && started) {
    said.push(
      end.tag === 'finished'
        ? `${subject.value} finished without ever reaching this expression.`
        : 'This expression was not reached before the run stopped.',
    )
  }
  switch (end.tag) {
    case 'finished':
      break
    case 'full':
      said.push(`${subject.value} was stopped after ${String(rows.length)} values.`)
      break
    case 'timeout':
      said.push(
        started
          ? `${subject.value} was stopped after ${String(VALUES_LIMIT_MS / 1000)} seconds.`
          : `The code before it took more than ${String(VALUES_LIMIT_MS / 1000)} seconds, so it never got to run.`,
      )
      break
    case 'error':
      said.push(
        started
          ? `The run stopped with an error: ${end.message}`
          : `The code before it stopped with an error: ${end.message}`,
      )
  }
  return said
})
</script>

<template>
  <div class="values-contents">
    <div class="values-toolbar">
      <code v-if="taken !== null" class="values-expression">{{ taken.expression }}</code>
      <!-- Live regions from the start, so what they say is announced when it
           appears rather than found only by someone who happens past it. -->
      <span class="values-stale" role="status">
        <em v-if="isStale">(Out of sync with the code)</em>
      </span>
    </div>
    <div class="values-body">
      <label v-if="taken !== null && taken.examples.length > 1" class="values-example">
        Example:
        <select
          :value="taken.example"
          @change="emit('chooseExample', Number(($event.target as HTMLSelectElement).value))"
        >
          <option v-for="(call, i) in taken.examples" :key="i" :value="i">
            {{ call }}
          </option>
        </select>
      </label>
      <p v-else-if="taken !== null && taken.examples.length === 1" class="values-example">
        Example: <code>{{ taken.examples[0] }}</code>
      </p>
      <!-- Above the table, since a long one would put it out of sight. -->
      <div role="status">
        <p v-if="snapshot.kind === 'message'">{{ snapshot.message }}</p>
        <p v-for="note in notes" :key="note">{{ note }}</p>
      </div>
      <table v-if="table.rows.length > 0">
        <thead>
          <tr>
            <th v-for="name in table.columns" :key="name" scope="col">{{ name }}</th>
            <th scope="col" class="values-value">value</th>
          </tr>
        </thead>
        <tbody>
          <tr v-for="(row, i) in table.rows" :key="i">
            <td v-for="(cell, j) in row.cells" :key="j">
              <!-- Indented under the call it came from, up to a point. -->
              <div
                class="values-cell"
                :style="
                  j === 0
                    ? { marginLeft: `${String(1.25 * Math.min(row.depth, 8))}em` }
                    : undefined
                "
              >
                <!-- The renderer draws void as nothing at all (#596), which here
                     would look like a value gone missing. -->
                <ValueRenderer
                  v-if="cell !== undefined"
                  :value="cell"
                  :program="programs[i][j]"
                />
                <code v-else>void</code>
              </div>
            </td>
            <td class="values-value">
              <div v-if="row.finished" class="values-cell">
                <ValueRenderer
                  v-if="row.value !== undefined"
                  :value="row.value"
                  :program="programs[i].at(-1)"
                />
                <code v-else>void</code>
              </div>
              <em v-else-if="taken?.end !== null">never finished</em>
            </td>
          </tr>
        </tbody>
      </table>
    </div>
  </div>
</template>

<style scoped>
.values-contents {
  flex: 1;
  min-height: 0;
  display: flex;
  flex-direction: column;
}

/* A strip, like the output's: it holds its height and reads as chrome. */
.values-toolbar {
  flex-shrink: 0;
  display: flex;
  align-items: baseline;
  justify-content: space-between;
  gap: var(--space-md);
  padding: var(--space-xs) var(--space-md);
  background: var(--surface-muted);
  border-bottom: 1px solid var(--border);
  font-size: var(--text-sm);
}

/* As written, so a long one can be recognised by its first few lines. */
.values-expression {
  min-width: 0;
  max-height: 4.5em;
  overflow: auto;
  white-space: pre;
}

.values-stale {
  flex-shrink: 0;
}

.values-body {
  flex: 1;
  min-height: 0;
  overflow: auto;
  padding: var(--space-md) var(--space-lg);
}

.values-example {
  display: block;
  margin: 0 0 var(--space-md);
}

.values-example select {
  max-width: 100%;
  padding: 0.2em 0.3em;
  border: 1px solid var(--border);
  border-radius: 4px;
  background-color: var(--surface);
  color: var(--fg);
  font-family: var(--font-mono);
  font-size: inherit;
}

table {
  border-collapse: collapse;
}

th,
td {
  padding: var(--space-xs) var(--space-md);
  border-bottom: 1px solid var(--border-muted);
  text-align: left;
  vertical-align: top;
}

th {
  font-family: var(--font-mono);
  font-size: var(--text-sm);
}

/* Set apart from the arguments, since it is what was asked for. */
.values-value {
  padding-left: var(--space-lg);
  border-left: 1px solid var(--border);
}

/* A long value scrolls in place rather than pushing the next row away. */
.values-cell {
  max-height: 12em;
  overflow: auto;
  overflow-wrap: anywhere;
}
</style>
