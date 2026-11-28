<script setup lang="ts">
import { computed } from 'vue'
import type { Range } from '../../../lpm'
import type { AstTreeNode } from '../../../scheme/ast-tree'

/**
 * One node of the syntax tree's outline, and everything under it.
 *
 * The original viewer's `renderNode`, as a component: a button per node behind
 * box-drawing rails, announced as "label, Level n, item i of k". Down goes to
 * the first child, Up to the parent, and Left and Right to the siblings; Tab
 * walks the nodes in source order.
 */
const props = defineProps<{
  node: AstTreeNode
  /** Child indices from the root, e.g. [0, 2] for a root's third child. */
  path: number[]
  /** How many siblings this node has, itself included. */
  total: number
  /** For each ancestor, whether a later sibling of it is still to be drawn. */
  rails: boolean[]
}>()

const emit = defineEmits<{
  select: [range: Range]
}>()

const index = computed(() => props.path[props.path.length - 1])
const isLast = computed(() => index.value === props.total - 1)

/** The tree's lines up to this node, e.g. "│   └── ". */
const prefix = computed(
  () =>
    props.rails.map((open) => (open ? '│   ' : '    ')).join('') +
    (isLast.value ? '└── ' : '├── '),
)

const pathKey = (path: number[]) => path.join('.')

/** Where each arrow key goes from here, or null when there is nowhere. */
function arrowTarget(key: string): number[] | null | undefined {
  const siblings = props.path.slice(0, -1)
  switch (key) {
    case 'ArrowDown':
      return props.node.children.length > 0 ? [...props.path, 0] : null
    case 'ArrowUp':
      return props.path.length > 1 ? siblings : null
    case 'ArrowRight':
      return [...siblings, index.value + 1]
    case 'ArrowLeft':
      return [...siblings, index.value - 1]
    default:
      return undefined
  }
}

function onKeydown(event: KeyboardEvent) {
  // Alt+Left is the browser's Back, and the others belong to someone else too.
  if (event.altKey || event.ctrlKey || event.metaKey) return
  const target = arrowTarget(event.key)
  if (target === undefined) return
  // Claimed even when there is nowhere to go, so the arrow never scrolls the
  // panel out from under the node instead.
  event.preventDefault()
  if (target === null) return
  const outline = (event.currentTarget as HTMLElement).closest('[data-ast-outline]')
  outline
    ?.querySelector<HTMLElement>(`[data-ast-path="${pathKey(target)}"]`)
    ?.focus()
}
</script>

<template>
  <div>
    <span class="ast-rails" aria-hidden="true">{{ prefix }}</span>
    <button
      type="button"
      class="ast-node"
      :data-ast-path="pathKey(path)"
      :aria-label="`${node.label}, Level ${path.length}, item ${index + 1} of ${total}`"
      @click="emit('select', node.range)"
      @keydown="onKeydown"
    >{{ node.label }}</button>
    <div v-if="node.children.length > 0">
      <AstOutlineNode
        v-for="(child, i) in node.children"
        :key="i"
        :node="child"
        :path="[...path, i]"
        :total="node.children.length"
        :rails="[...rails, !isLast]"
        @select="(range: Range) => emit('select', range)"
      />
    </div>
  </div>
</template>

<style scoped>
.ast-rails {
  opacity: 0.6;
}

.ast-node {
  padding: 0 var(--space-xs);
  font: inherit;
  color: inherit;
  background: none;
  border: 1px solid transparent;
  border-radius: var(--radius-sm);
  cursor: pointer;
}

.ast-node:hover {
  background: var(--surface-hover);
}
</style>
