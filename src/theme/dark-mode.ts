/**
 * Whether the page is dark, apart from the rest of the theme module so that
 * asking does not load Vue: the prelude asks, and so the CLI would load it too.
 *
 * As in index.ts, every access to window / document is guarded.
 */

const hasWindow = typeof window !== 'undefined'
const hasDocument = typeof document !== 'undefined'

/** Whether the operating system or browser asks pages to be dark. */
export function systemPrefersDark(): boolean {
  // jsdom does not implement matchMedia, so this is not the dead check the
  // DOM lib makes it look like -- the specs run without one (#154).
  // eslint-disable-next-line @typescript-eslint/no-unnecessary-condition
  if (!hasWindow || !window.matchMedia) {
    return false
  }
  return window.matchMedia('(prefers-color-scheme: dark)').matches
}

/**
 * The color schemes the page says it supports, e.g. `light dark`: from its
 * stylesheet, else its `<meta name="color-scheme">`, which the computed style
 * does not reflect. `normal` when it says nothing, which draws as light.
 */
function pageColorScheme(): string {
  const { colorScheme } = getComputedStyle(document.documentElement)
  return colorScheme === 'normal'
    ? (document
        .querySelector('meta[name="color-scheme"]')
        ?.getAttribute('content') ?? 'normal')
    : colorScheme
}

/**
 * Whether the page is drawn in dark mode right now, for native code to ask as
 * it runs. A Vue component should read `currentTheme`, which is reactive.
 *
 * Asks the page rather than the stored preference: a reading that embeds
 * Scamper is drawn in the scheme *it* declares, so it is light unless it says
 * otherwise, however dark the reader's system is. Only what the page declares
 * as a whole counts, not a scheme set on `<body>` or some other part of it.
 *
 * @returns false where there is no page, e.g. under the CLI.
 */
export function isDarkMode(): boolean {
  if (!hasDocument) {
    return false
  }
  const scheme = pageColorScheme()
  if (!scheme.includes('dark')) {
    return false
  }
  // A page that supports both is drawn as the system prefers.
  return scheme.includes('light') ? systemPrefersDark() : true
}
