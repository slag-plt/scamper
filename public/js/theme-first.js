// Applies the theme that was chosen here before the page is painted, so that it does not
// flash. `src/theme/index.ts` takes over from there. A file, since the policy in the
// Caddyfile allows no script within a page.
try {
  const theme = localStorage.getItem('scamper-theme')
  if (theme === 'light' || theme === 'dark') {
    document.documentElement.setAttribute('data-theme', theme)
  }
} catch {
  // This browser keeps nothing, so nothing was chosen.
}
