<script setup lang="ts">
import type { AstTreeNode } from '../../../scheme/ast-tree'

/**
 * One node of the syntax tree's diagram, and everything under it.
 *
 * The original viewer's `buildTreeHTML`: nested lists whose connecting lines
 * are drawn in CSS, from the stylesheet its tree window carried. A picture,
 * so it has no controls; the outline is the tree to navigate.
 */
defineProps<{
  node: AstTreeNode
}>()
</script>

<template>
  <li>
    <div class="box">{{ node.label }}</div>
    <ul v-if="node.children.length > 0">
      <AstDiagramNode v-for="(child, i) in node.children" :key="i" :node="child" />
    </ul>
  </li>
</template>

<style scoped>
/* Each child hangs from a bar its siblings share: the bar is the two halves
   of every child's top edge, and the stem down to the box is the side of one
   half. */
ul {
  position: relative;
  display: flex;
  justify-content: center;
  margin: 0;
  padding: 20px 0 0;
}

li {
  position: relative;
  padding: 20px 5px 0;
  text-align: center;
  list-style-type: none;
}

li::before,
li::after {
  content: '';
  position: absolute;
  top: 0;
  width: 50%;
  height: 20px;
  border-top: 1px solid var(--border);
}

li::before {
  right: 50%;
}

li::after {
  left: 50%;
  border-left: 1px solid var(--border);
}

/* The bar stops at the outermost children rather than running past them, and
   an only child -- a root, say -- hangs straight from its parent's stem. */
li:first-child::before,
li:last-child::after {
  border-top: none;
}

li:last-child::before {
  border-right: 1px solid var(--border);
}

li:only-child::before,
li:only-child::after {
  display: none;
}

li:only-child {
  padding-top: 0;
}

/* The stem from a parent down to its children's bar. */
li > ul::before {
  content: '';
  position: absolute;
  top: 0;
  left: 50%;
  height: 20px;
  border-left: 1px solid var(--border);
}

.box {
  display: inline-block;
  padding: 8px 16px;
  font-family: var(--font-sans);
  font-size: var(--text-md);
  white-space: nowrap;
  background-color: var(--surface);
  border: 1px solid var(--modal-border);
  border-radius: 16px;
}
</style>
