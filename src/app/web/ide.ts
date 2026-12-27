import { createApp } from 'vue'
import IdeApp from './components/IdeApp.vue'
import { initialize } from '../../scamper'
import { localBackend, setBackend } from '../../fs'
import { BROWSER_SCRATCH } from '../../fs/browser-projects'
import { MemoryFileSystem } from '../../fs/memory'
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

/**
 * Asks whoever has a window that keeps no files (#915) whether to work without saving.
 * Otherwise nobody would know that a reload loses everything.
 * @param others what else there is to do
 * @returns once the answer is yes
 */
function askToWorkUnsaved({ message }: NoStorageError, others: Node[]): Promise<void> {
  return new Promise((resolve) => {
    const button = document.createElement('button')
    button.type = 'button'
    button.textContent = 'Work without saving'
    button.addEventListener('click', () => {
      app?.replaceChildren()
      resolve()
    })
    const choices = document.createElement('span')
    choices.className = 'startup-choices'
    choices.append(...others.flatMap((other) => [other, ' · ']), button)
    say(`${message} `, choices)
  })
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
  const signIn = serverSession()?.methods.password === true
    ? [linkTo(projectsPageWithout(projectInAddress()), 'Sign in to work with the files in your account')]
    : []
  if (!(e instanceof NoStorageError)) {
    const reason = e instanceof Error ? e.message : String(e)
    say(`Scamper cannot open the files in this browser. (${reason}) `, ...signIn)
    throw e
  }
  console.warn(e)
  await askToWorkUnsaved(e, signIn)
  setBackend({ ...localBackend(new MemoryFileSystem()), isInMemory: true })
  isHere = true
}
if (isHere) {
  await initialize()
  createApp(IdeApp).mount('#app')
} else {
  leaveFor(projectsPageWithout(projectInAddress()), 'replace')
}
