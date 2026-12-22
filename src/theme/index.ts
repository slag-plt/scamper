import { ref } from 'vue'

/**
 * Light/dark theme state, shared across every Scamper app.
 *
 * The source of truth for CSS is the `data-theme` attribute on <html> plus the
 * `light-dark()` tokens in public/css/theme.css. This module keeps a reactive
 * mirror for Vue components and resolves tokens for non-CSS surfaces (canvas,
 * Chart.js). A no-flash inline <head> script applies the persisted choice
 * before first paint; this module takes over once the app boots.
 *
 * N.B., this module is transitively imported by JS renderers that also load in
 * non-browser environments (the Node CLI, jsdom tests), so every access to
 * window / document / localStorage is guarded.
 */

export type Theme = 'light' | 'dark'

const STORAGE_KEY = 'scamper-theme'

const hasWindow = typeof window !== 'undefined'
const hasDocument = typeof document !== 'undefined'

function systemPrefersDark(): boolean {
  // jsdom does not implement matchMedia, so this is not the dead check the
  // DOM lib makes it look like -- the specs run without one (#154).
  // eslint-disable-next-line @typescript-eslint/no-unnecessary-condition
  if (!hasWindow || !window.matchMedia) {
    return false
  }
  return window.matchMedia('(prefers-color-scheme: dark)').matches
}

/** The user's explicit override, if any. */
function storedTheme(): Theme | null {
  try {
    const v = localStorage.getItem(STORAGE_KEY)
    return v === 'light' || v === 'dark' ? v : null
  } catch {
    return null
  }
}

/** The theme currently in effect: an explicit override, else the OS default. */
export function effectiveTheme(): Theme {
  return storedTheme() ?? (systemPrefersDark() ? 'dark' : 'light')
}

/** Reactive current theme, for Vue components (e.g. the toggle icon). */
export const currentTheme = ref<Theme>(effectiveTheme())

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
 * it runs. A Vue component should read {@link currentTheme}, which is reactive.
 *
 * Asks the page rather than the stored preference: a reading that embeds
 * Scamper is drawn in the scheme *it* declares, so it is light unless it says
 * otherwise, however dark the reader's system is.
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

/** Applies and persists an explicit theme choice. */
export function setTheme(theme: Theme): void {
  try {
    localStorage.setItem(STORAGE_KEY, theme)
  } catch {
    // Ignore storage failures (e.g. private mode); the in-page theme still applies.
  }
  if (hasDocument) {
    document.documentElement.setAttribute('data-theme', theme)
  }
  currentTheme.value = theme
  if (hasWindow) {
    window.dispatchEvent(new CustomEvent<Theme>('themechange', { detail: theme }))
  }
}

/** Flips between light and dark. */
export function toggleTheme(): void {
  setTheme(currentTheme.value === 'dark' ? 'light' : 'dark')
}

/**
 * Resolves a CSS color token (including `light-dark()`) to a concrete color
 * string, for canvas / Chart.js which cannot consume CSS variables directly.
 * @param name a custom-property name, e.g. '--canvas-surface'
 * @returns a resolved color string, or '' when no DOM is available.
 */
export function readColorToken(name: string): string {
  if (!hasDocument) {
    return ''
  }
  const probe = document.createElement('span')
  probe.style.color = `var(${name})`
  probe.style.display = 'none'
  document.documentElement.appendChild(probe)
  const color = getComputedStyle(probe).color
  probe.remove()
  return color
}

/**
 * Subscribes to theme changes (for non-Vue renderers that must repaint, e.g.
 * canvas drawings and Chart.js). Fires on both explicit toggles and OS changes.
 * @returns an unsubscribe function (a no-op when there is no window).
 */
export function onThemeChange(cb: (theme: Theme) => void): () => void {
  if (!hasWindow) {
    return () => {
      /* nothing was subscribed */
    }
  }
  const handler = (e: Event) => { cb((e as CustomEvent<Theme>).detail) }
  window.addEventListener('themechange', handler)
  return () => { window.removeEventListener('themechange', handler) }
}

// Track OS changes while running: when the user hasn't set an explicit override,
// follow the system preference live (CSS updates via color-scheme; this keeps
// the Vue mirror and canvas renderers in sync).
// As in systemPrefersDark: jsdom has no matchMedia.
// eslint-disable-next-line @typescript-eslint/no-unnecessary-condition
if (hasWindow && window.matchMedia) {
  window
    .matchMedia('(prefers-color-scheme: dark)')
    .addEventListener('change', (e) => {
      if (storedTheme() !== null) {
        return
      }
      const theme: Theme = e.matches ? 'dark' : 'light'
      currentTheme.value = theme
      window.dispatchEvent(
        new CustomEvent<Theme>('themechange', { detail: theme }),
      )
    })
}
