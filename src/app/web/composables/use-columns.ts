import { provide, ref } from 'vue'
import { ColumnsKey } from '../../../scheme/ast-components/columns'
import { PRINT_WIDTH } from '../../../scheme/style'

/**
 * Has the values below this component laid out for its width.
 *
 * @returns what a ColumnRuler in it tells that width to.
 */
export function provideColumns(): (measured: number) => void {
  const columns = ref(PRINT_WIDTH)
  provide(ColumnsKey, columns)
  return (measured) => {
    columns.value = measured
  }
}
