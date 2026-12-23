import type { ComputedRef, InjectionKey } from 'vue'

/** What a value being drawn tells the values drawn inside it. */
export interface Nesting {
  /** How many values it is inside. */
  depth: number
  /** Whether the values inside it are known to have no loop. */
  loopFree: ComputedRef<boolean>
}

export const NestingKey: InjectionKey<Nesting> = Symbol('Nesting')
