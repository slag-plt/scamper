<script setup lang="ts">
import { ref } from 'vue'
import type { Range } from '../../../lpm'
import type { AstSnapshot } from '../composables/use-syntax-tree'
import AstOutlineNode from './AstOutlineNode.vue'
import AstDiagramNode from './AstDiagramNode.vue'

/**
 * The syntax tree panel's contents: the open file's AST, two ways.
 *
 * The outline is the original viewer's accessible tree, a button per node with
 * a prose description of the whole file under it; choosing a node selects its
 * code. The diagram is the picture its tree window drew.
 */
defineProps<{
  snapshot: AstSnapshot
  /** True once the file has been edited since the snapshot was taken. */
  isStale: boolean
}>()

const emit = defineEmits<{
  select: [range: Range]
  refresh: []
}>()

const mode = ref<'outline' | 'diagram'>('outline')

/** The original viewer's instructions, read when its heading takes focus. */
const INSTRUCTIONS =
  'Abstract Syntax Tree... Navigation instructions: use tab to traverse the ' +
  'tree in the order of node position on the code, or use "left/right" ' +
  'arrows for visiting neighbors, "down arrow" to visit children, and "up ' +
  'arrow" to go to parent'
</script>

<template>
  <div class="ast-contents">
    <div class="ast-toolbar">
      <div class="ast-modes" role="group" aria-label="Syntax tree view">
        <button
          type="button"
          class="icon-button"
          :class="{ active: mode === 'outline' }"
          :aria-pressed="mode === 'outline'"
          @click="mode = 'outline'"
        >
          <i class="fa-solid fa-list" aria-hidden="true"></i>&nbsp;Outline
        </button>
        <button
          type="button"
          class="icon-button"
          :class="{ active: mode === 'diagram' }"
          :aria-pressed="mode === 'diagram'"
          @click="mode = 'diagram'"
        >
          <i class="fa-solid fa-sitemap" aria-hidden="true"></i>&nbsp;Diagram
        </button>
      </div>
      <div class="ast-status">
        <!-- A live region from the start, so the note is announced when it
             appears rather than found only by someone who happens past it. -->
        <span class="ast-stale" role="status">
          <em v-if="isStale">(Out of sync with the code)</em>
        </span>
        <button
          type="button"
          class="icon-button fa-solid fa-rotate-right"
          title="Rebuild the tree from the code as it is now"
          aria-label="Refresh syntax tree"
          @click="emit('refresh')"
        ></button>
      </div>
    </div>

    <div class="ast-body">
      <!-- Always present, like the out-of-sync note, so an error that Refresh
           brings is announced rather than silently replacing the tree. -->
      <div role="status">
        <p v-if="snapshot.kind === 'error'" class="ast-error">
          The syntax tree needs a program that parses: {{ snapshot.message }}
        </p>
      </div>
      <template v-if="snapshot.kind === 'tree' && mode === 'outline'">
        <h2 class="ast-heading" tabindex="0" :aria-label="INSTRUCTIONS">
          Abstract Syntax Tree
        </h2>
        <!-- A group rather than a tree: its nodes are buttons that announce
             their own level and position, where a tree would need treeitems
             and the navigation keys that come with them. -->
        <div
          class="ast-outline"
          role="group"
          aria-label="Abstract syntax tree"
          data-ast-outline
        >
          <AstOutlineNode
            v-for="(node, i) in snapshot.nodes"
            :key="i"
            :node="node"
            :path="[i]"
            :total="snapshot.nodes.length"
            :rails="[]"
            @select="(range: Range) => emit('select', range)"
          />
        </div>
        <div
          class="ast-description"
          tabindex="0"
          role="region"
          aria-label="Description of the syntax tree"
        >
          {{ snapshot.description }}
        </div>
      </template>
      <div v-else-if="snapshot.kind === 'tree'" class="ast-diagram">
        <div v-for="(node, i) in snapshot.nodes" :key="i" class="tree">
          <ul>
            <AstDiagramNode :node="node" />
          </ul>
        </div>
      </div>
    </div>
  </div>
</template>

<style scoped>
.ast-contents {
  flex: 1;
  min-height: 0;
  display: flex;
  flex-direction: column;
}

/* A strip, like the output's: it holds its height and reads as chrome. */
.ast-toolbar {
  flex-shrink: 0;
  display: flex;
  align-items: center;
  justify-content: space-between;
  gap: var(--space-md);
  padding: var(--space-xs) var(--space-md);
  background: var(--surface-muted);
  border-bottom: 1px solid var(--border);
}

.ast-modes,
.ast-status {
  display: flex;
  align-items: center;
  gap: var(--space-xs);
}

.ast-status {
  min-width: 0;
  font-size: var(--text-sm);
}

.ast-stale {
  min-width: 0;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}

/* A choice between two, so the chosen one has to look pressed -- hovered too,
   which the shared hover rule would otherwise repaint. */
.icon-button.active,
.icon-button.active:hover:not(:disabled) {
  background: var(--accent);
  color: var(--accent-fg);
}

.ast-body {
  flex: 1;
  min-height: 0;
  overflow: auto;
  padding: var(--space-md) var(--space-lg);
}

.ast-heading {
  margin: 0 0 var(--space-md);
  font-size: var(--text-base);
}

.ast-outline {
  font-family: var(--font-mono);
  white-space: pre;
}

.ast-description {
  margin-top: var(--space-lg);
  padding-top: var(--space-md);
  border-top: 1px solid var(--border);
  font-size: var(--text-md);
}

.ast-error {
  margin: 0;
  font-style: italic;
}

/* The statements side by side, each its own tree, as the tree window had them. */
.ast-diagram {
  white-space: nowrap;
}

.tree {
  display: inline-block;
  vertical-align: top;
  margin: 0 var(--space-xl) var(--space-3xl) 0;
  padding-top: var(--space-xl);
  border-top: 1px dashed var(--border);
}

.tree > ul {
  display: flex;
  justify-content: center;
  margin: 0;
  padding: 0;
}
</style>
