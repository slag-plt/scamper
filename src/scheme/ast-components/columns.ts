import type { InjectionKey, Ref } from 'vue'

/**
 * How many characters fit on a line where values are drawn, up to the width
 * that code is formatted to. Whatever window they are in measures and provides
 * it (see ColumnRuler.vue).
 */
export const ColumnsKey: InjectionKey<Readonly<Ref<number>>> = Symbol('Columns')
