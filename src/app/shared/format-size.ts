const SIZE_UNITS = ['B', 'KB', 'MB', 'GB', 'TB']

/**
 * @returns `bytes` in the largest unit that leaves a number worth reading,
 *          e.g. `0 B`, `1.5 KB`, `212 MB`
 */
export function formatSize(bytes: number): string {
  if (!Number.isFinite(bytes) || bytes < 0) return '—'
  let size = bytes
  let unit = 0
  while (size >= 1024 && unit < SIZE_UNITS.length - 1) {
    size /= 1024
    unit++
  }
  // Whole bytes are whole; above that one decimal is enough, and past 10 of a
  // unit even that is noise.
  const shown =
    unit === 0
      ? Math.round(size).toString()
      : size < 10
        ? size.toFixed(1)
        : Math.round(size).toString()
  return `${shown} ${SIZE_UNITS[unit]}`
}
