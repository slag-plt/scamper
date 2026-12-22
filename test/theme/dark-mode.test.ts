import { afterEach, describe, expect, test, vi } from 'vitest'
import { isDarkMode } from '../../src/theme'
import { runProgram } from '../harness'

// #781: a program, or a renderer, can ask whether it is drawn in dark mode.
// The answer is the page's, not the stored preference's: a reading that embeds
// Scamper decides its own scheme.

/** Makes the system prefer dark or light, which jsdom has no notion of. */
function stubSystem(prefersDark: boolean): void {
  vi.stubGlobal('matchMedia', (query: string) => ({
    matches: prefersDark && query === '(prefers-color-scheme: dark)',
  }))
}

/** Declares the page's color scheme as theme.css does, in a stylesheet. */
function declareInStyle(scheme: string): void {
  const style = document.createElement('style')
  style.textContent = `:root { color-scheme: ${scheme}; }`
  document.head.appendChild(style)
}

/** Declares it in a <meta> tag instead, as a reading might. */
function declareInMeta(scheme: string): void {
  const meta = document.createElement('meta')
  meta.name = 'color-scheme'
  meta.content = scheme
  document.head.appendChild(meta)
}

afterEach(() => {
  vi.unstubAllGlobals()
  vi.resetModules()
  document.head.innerHTML = ''
})

describe('isDarkMode', () => {
  // `light dark` is what the IDE declares until someone picks a theme.
  test.each([
    { scheme: 'dark', system: false, dark: true },
    { scheme: 'light', system: true, dark: false },
    { scheme: 'light dark', system: true, dark: true },
    { scheme: 'light dark', system: false, dark: false },
  ])(
    'a page declaring "$scheme" when the system prefers dark is $system: $dark',
    ({ scheme, system, dark }) => {
      stubSystem(system)
      declareInStyle(scheme)
      expect(isDarkMode()).toBe(dark)
    },
  )

  test('a page that declares nothing is light, even on a dark system', () => {
    stubSystem(true)
    expect(isDarkMode()).toBe(false)
  })

  test('a scheme declared only in a <meta> tag counts', () => {
    stubSystem(false)
    declareInMeta('dark')
    expect(isDarkMode()).toBe(true)
  })

  test('a stylesheet wins over the <meta> tag', () => {
    stubSystem(true)
    declareInMeta('dark')
    declareInStyle('light')
    expect(isDarkMode()).toBe(false)
  })

  test('there is no dark mode without a page', async () => {
    vi.stubGlobal('document', undefined)
    vi.resetModules()
    const fresh = await import('../../src/theme')
    expect(fresh.isDarkMode()).toBe(false)
  })
})

describe('dark-mode?', () => {
  test('answers for the page as the call is made', async () => {
    stubSystem(false)
    expect(await runProgram('(dark-mode?)')).toEqual(['#f'])
    declareInStyle('dark')
    expect(await runProgram('(dark-mode?)')).toEqual(['#t'])
  })

  test('chooses a color', async () => {
    declareInStyle('dark')
    expect(
      await runProgram('(if (dark-mode?) "white" "black")'),
    ).toEqual(['"white"'])
  })
})
