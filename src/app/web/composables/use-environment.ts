import { computed, ref, shallowRef, type ComputedRef, type Ref } from 'vue'
import type { Env, Value } from '../../../lpm/lang'
import { isJsFunction, structFnRoleOf } from '../../../lpm/util'

/**
 * The bindings a program made at its top level, in the order it first made
 * them, less the constructor, predicate and accessors each `struct` form
 * defines: those are the form's doing rather than the student's, and would
 * bury what they did define. One given another name is theirs.
 */
export function bindingsOf(env: Env): [string, Value][] {
  return env.getTopLevel().filter(
    ([name, value]) =>
      structFnRoleOf(value) === undefined ||
      (isJsFunction(value) && value.name !== name),
  )
}

export interface Environment {
  /** Whether the panel is open. */
  readonly isOpen: Readonly<Ref<boolean>>
  /**
   * The bindings of the last run to finish, or null when none has since the
   * file opened.
   */
  readonly bindings: ComputedRef<[string, Value][] | null>
  /** Notes the top level a run left. Kept while the panel is closed, too. */
  record: (env: Env) => void
  /** Forgets the last run, whose file is no longer the one open. */
  forget: () => void
  open: () => void
  close: () => void
}

/**
 * The Environment panel's state: the top level that the last run of the file
 * to finish left behind.
 *
 * It follows the runs rather than being a snapshot taken on request: a run is
 * already the moment the bindings change, and live evaluation only runs once
 * typing stops, so a drawing is not redrawn under someone reading it. Every
 * run is noted, so the panel opens on the last one rather than on nothing.
 */
export function useEnvironment(): Environment {
  const isOpen = ref(false)
  // A top level is persistent, so holding the last one costs one reference.
  const env = shallowRef<Env | null>(null)
  return {
    isOpen,
    bindings: computed(() =>
      env.value === null ? null : bindingsOf(env.value),
    ),
    record: (e) => {
      env.value = e
    },
    forget: () => {
      env.value = null
    },
    open: () => {
      isOpen.value = true
    },
    close: () => {
      isOpen.value = false
    },
  }
}
