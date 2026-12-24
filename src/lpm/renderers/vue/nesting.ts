import type { ComputedRef, InjectionKey } from 'vue'
import type { Value } from '../../lang'

/** What a value being drawn tells the values drawn inside it. */
export interface Nesting {
  /** How many values it is inside. */
  depth: number
  /** Whether the values inside it are known to have no loop. */
  loopFree: ComputedRef<boolean>
  /** @returns whether `v` is this value, or one that it is inside. */
  isWithin: (v: Value) => boolean
  /** Whether the program's renderers have been asked about the values inside it. */
  hasAsked?: boolean
}

export const NestingKey: InjectionKey<Nesting> = Symbol('Nesting')
