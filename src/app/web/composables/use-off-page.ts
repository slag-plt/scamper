import { nextTick, ref, watch, type Ref } from 'vue'

/**
 * Takes the panels off the page while a dialog is open that no program may see (#1005).
 *
 * @param isOpen whether the dialog is
 * @param area the element with the panels. A `<KeepAlive>` in it has to keep them as they
 *        are, and this remembers how far each was scrolled, which is not kept.
 * @returns whether the panels have to be off the page now
 */
export function useOffPage(isOpen: Ref<boolean>, area: Ref<HTMLElement | null>): Ref<boolean> {
  const isOff = ref(false)
  let scrolled: { element: Element; top: number; left: number }[] = []

  // Once the dialog has opened, since that looks at whether someone was typing (#954).
  watch(isOpen, async () => {
    if (isOpen.value) {
      scrolled = [...area.value?.querySelectorAll('*') ?? []]
        .map((element) => ({ element, top: element.scrollTop, left: element.scrollLeft }))
        .filter(({ top, left }) => top !== 0 || left !== 0)
    }
    isOff.value = isOpen.value
    if (isOpen.value) return
    await nextTick()
    for (const { element, top, left } of scrolled) {
      element.scrollTop = top
      element.scrollLeft = left
    }
  }, { flush: 'post' })

  return isOff
}
