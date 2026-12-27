import { nextTick, ref, shallowRef, type ShallowRef } from 'vue'

/** The menu of a row in a list, which opens below the button in that row. */
export function useRowMenu<Row extends { id: string }>() {
  /** The row whose menu is open, if one is. */
  const menuFor: ShallowRef<Row | null> = shallowRef(null)
  const menuPos = ref({ x: 0, y: 0 })

  /** Opens the menu below its button, or closes it. */
  async function toggleMenu(row: Row, event: MouseEvent) {
    const button = event.currentTarget as HTMLElement
    const isOpen = menuFor.value?.id === row.id
    // That of another row too. It gives the focus back to its own button, and the next
    // menu to whatever has it as it opens.
    menuFor.value = null
    if (isOpen) return
    await nextTick()
    button.focus()
    const { left, bottom } = button.getBoundingClientRect()
    menuPos.value = { x: left, y: bottom + 2 }
    menuFor.value = row
  }

  return { menuFor, menuPos, toggleMenu }
}
