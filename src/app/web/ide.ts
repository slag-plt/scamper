import { createApp } from 'vue'
import IdeApp from './components/IdeApp.vue'
import { initialize } from '../../scamper'
import { BROWSER_SCRATCH } from '../../fs/browser-projects'
import { addressWith } from './page-project'
import { initializeBackend } from './server-session'
// Bundled via the entry (not a relative <link>) so it resolves no matter what
// URL the IDE is served at -- see devFlatHtmlPlugin / flattenHtmlPlugin.
import './index.css'

const app = document.querySelector('#app')

/** Shows `message`, and what else there is, for as long as the IDE cannot start. */
function say(message: string, ...rest: Node[]) {
  const paragraph = document.createElement('p')
  paragraph.className = 'startup-message'
  paragraph.setAttribute('role', 'alert')
  paragraph.append(message, ...rest)
  app?.replaceChildren(paragraph)
}

function sayAway() {
  const link = document.createElement('a')
  link.href = addressWith(BROWSER_SCRATCH)
  link.textContent = 'Work with the files in this browser instead'
  say(
    'Scamper cannot open your files at the moment, since the server does not answer. ' +
    'It keeps trying. ', link)
}

// Before the app mounts, so IdeApp finds a backend already chosen: a page shows the
// files of one project for as long as it lives.
try {
  await initializeBackend(sayAway)
} catch (e) {
  // Which only the browser's own storage can bring about.
  say(
    'Scamper cannot keep files in this browser, as in some private windows. Please open ' +
    `it in an ordinary window or in another browser. (${e instanceof Error ? e.message : String(e)})`)
  throw e
}
await initialize()
createApp(IdeApp).mount('#app')
