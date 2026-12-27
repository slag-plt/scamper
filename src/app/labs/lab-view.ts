import { ref } from 'vue'

const VIEW_KEY = 'scamper.labs.view'

export type LabView = 'tiles' | 'list'

function storedView(): LabView {
  try {
    return localStorage.getItem(VIEW_KEY) === 'list' ? 'list' : 'tiles'
  } catch {
    return 'tiles' // no storage
  }
}

/** How the page of a lab shows its groups, which this browser remembers. */
export const labView = ref<LabView>(storedView())

export function setLabView(view: LabView): void {
  labView.value = view
  try {
    localStorage.setItem(VIEW_KEY, view)
  } catch {
    // It applies to this page regardless.
  }
}
