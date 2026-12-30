// Says so if a part of the page's code does not arrive, as when the connection breaks for a
// moment. Otherwise the page would stay blank. A file, since the policy in the Caddyfile
// allows no script within a page, and loaded first, so that it is there when the rest is not.
{
  // WebKit, and so Safari, remembers which file of these was lost, and does not ask for it
  // when the page is loaded again, only once something else does.
  const askAgain = () => Promise.allSettled(
    [...document.querySelectorAll('link[rel="modulepreload"]')].map(async ({ href }) => {
      const file = await fetch(href, { signal: AbortSignal.timeout(10_000) })
      await file.arrayBuffer()
    }),
  )

  const sayMissing = () => {
    const app = document.getElementById('app')
    // Vue marks it once the page is up. What is missing then is for the page to say.
    if (app === null || app.hasAttribute('data-v-app')) return

    const reload = document.createElement('button')
    reload.type = 'button'
    reload.textContent = 'Reload'
    reload.addEventListener('click', async () => {
      reload.textContent = 'Reloading…'
      await askAgain()
      location.reload()
    })
    const choices = document.createElement('span')
    choices.className = 'startup-choices'
    choices.append(reload)

    const message = document.createElement('p')
    message.className = 'startup-message'
    message.setAttribute('role', 'alert')
    message.append(
      'A part of Scamper could not be loaded, since the connection broke or there is a new ' +
        'version. Reload the page to try again. ',
      choices,
    )
    app.replaceChildren(message)
  }

  // What the page cannot even start without. Such an event does not bubble, hence `true`.
  window.addEventListener('error', ({ target }) => {
    if (target instanceof HTMLScriptElement && target.type === 'module') sayMissing()
  }, true)
  // What it asks for as it starts, such as the standard library.
  window.addEventListener('vite:preloadError', sayMissing)
}
