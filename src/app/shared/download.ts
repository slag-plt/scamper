import { baseName } from '../../fs/fs'

/**
 * How long to keep a file for the browser, which takes it shortly after the click and not
 * during it. Too long costs a little memory, and too short the download.
 */
const KEPT_MS = 10_000

/**
 * Hands `contents` to the browser as a download.
 * @param filename what to call it, less its folder
 */
export function download(filename: string, contents: Blob): void {
  const url = URL.createObjectURL(contents)
  const link = document.createElement('a')
  link.href = url
  link.download = baseName(filename)
  link.click()
  setTimeout(() => { URL.revokeObjectURL(url) }, KEPT_MS)
}
