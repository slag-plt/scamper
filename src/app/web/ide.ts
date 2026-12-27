import { createApp } from 'vue'
import IdeApp from './components/IdeApp.vue'
import { initialize } from '../../scamper'
import { BROWSER_SCRATCH } from '../../fs/browser-projects'
import { NoStorageError } from '../../fs/opfs'
import {
  addressWith,
  leaveFor,
  projectInAddress,
  projectsPageWithout,
} from './page-project'
import { initializeBackend, serverSession } from './server-session'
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

function linkTo(href: string, text: string): HTMLAnchorElement {
  const link = document.createElement('a')
  link.href = href
  link.textContent = text
  return link
}

function sayAway(hasStorage: boolean) {
  say(
    'Scamper cannot open your files at the moment, since the server does not answer. ' +
    'It keeps trying. ',
    ...(hasStorage
      ? [linkTo(addressWith(BROWSER_SCRATCH), 'Work with the files in this browser instead')]
      : []))
}

// Before the app mounts, so IdeApp finds a backend already chosen: a page shows the
// files of one project for as long as it lives.
let isHere: boolean
try {
  isHere = await initializeBackend(sayAway)
} catch (e) {
  // Which only the browser's own storage can bring about.
  const reason = e instanceof Error ? e.message : String(e)
  say(
    e instanceof NoStorageError
      ? `${reason} `
      : `Scamper cannot open the files in this browser. (${reason}) `,
    ...(serverSession()?.methods.password === true
      ? [linkTo(projectsPageWithout(projectInAddress()), 'Sign in to work with the files in your account')]
      : []))
  throw e
}
if (isHere) {
  await initialize()
  createApp(IdeApp).mount('#app')
} else {
  leaveFor(projectsPageWithout(projectInAddress()), 'replace')
}
