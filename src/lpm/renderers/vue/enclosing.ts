import type { InjectionKey } from 'vue'
import type { Value } from '../../lang'

/** The values that the one being drawn is inside, outermost first. */
export const EnclosingKey: InjectionKey<() => Value[]> = Symbol('Enclosing')
