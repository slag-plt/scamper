import type { Extension } from '@codemirror/state'
import { keymap } from '@codemirror/view'
import {
  LSPClient,
  closeReferencePanel,
  findReferences,
  hoverTooltips,
  jumpToDefinition,
  serverCompletion,
  serverDiagnostics,
  signatureHelp,
} from '@codemirror/lsp-client'
import type { ScamperError } from '../../../../lpm'
import { ScamperLanguageServer } from './server'
import { autoSuggest } from '../../editor-prefs'
import { setCodeProblems } from '../../code-problems'
import { createInProcessTransport } from './transport'
import { occurrenceHighlighter } from './highlight-extension'

// Navigation keybindings. Deliberately not the library defaults (F12 /
// Shift-F12), which browsers hijack for devtools.
const navigationKeymap = keymap.of([
  { key: 'Alt-.', run: jumpToDefinition, preventDefault: true },
  { key: 'Shift-Alt-.', run: findReferences, preventDefault: true },
  { key: 'Escape', run: closeReferencePanel },
])

// The editor shows one Scamper file at a time, so a single stable URI is
// enough: switching files closes and reopens this URI with the new contents.
const SCAMPER_DOC_URI = 'inmemory://main.scm'
const SCAMPER_LANGUAGE_ID = 'scheme'

// What can be typed with the list of names still open: the rest of a name, which can have
// a hyphen, `?` or `!` in it. After a dot, the names are those of a module.
const REST_OF_NAME = /^[^\s()[\]{}'";&.]*$/

let client: LSPClient | undefined
let server: ScamperLanguageServer | undefined

/**
 * The shared LSP client, created and connected to the in-process Scamper
 * server on first use. Lazy so importing this module has no side effects
 * (e.g. under SSR or tests).
 */
function getClient(): LSPClient {
  if (client === undefined) {
    server = new ScamperLanguageServer({
      automaticSignatureHelp: () => autoSuggest.value,
      onAnalysis: (uri, found) => {
        if (uri === SCAMPER_DOC_URI) setCodeProblems(found)
      },
    })
    client = new LSPClient({
      // Editor features; each stays dormant until the server advertises the
      // matching capability (see ScamperLanguageServer). client.plugin() below
      // pulls these into the editor.
      extensions: [
        hoverTooltips(),
        serverCompletion({ validFor: REST_OF_NAME }),
        signatureHelp(),
        serverDiagnostics(),
        occurrenceHighlighter(),
        navigationKeymap,
      ],
    }).connect(createInProcessTransport(server))
  }
  return client
}

/**
 * CodeMirror extension connecting an editor to the in-process Scamper language
 * server: hover docs, completion, signature help, diagnostics, occurrence
 * highlighting, goto-definition (Alt-.), and find-references (Shift-Alt-.).
 *
 * @param uri which document this editor holds. One per editor: the default
 *        workspace refuses two views on one URI, and two editors sharing a URI
 *        would be two editors overwriting one document's contents. Defaults to
 *        the file the IDE is editing.
 */
export function scamperLspExtensions(uri = SCAMPER_DOC_URI): Extension {
  return getClient().plugin(uri, SCAMPER_LANGUAGE_ID)
}

/**
 * Sets the source `uri` is analysed inside: the program it is a continuation
 * of. For a REPL cell that is the file the session was seeded from and the
 * entries before it, which is what makes a name defined out there resolve in
 * here (#399).
 *
 * A document with a context is not linted -- see the server's
 * publishDiagnostics.
 * @param folder the folder that the program is in
 */
export function setLspContext(uri: string, context: string, folder: string): void {
  getClient()
  server?.setFolder(uri, folder)
  server?.setContext(uri, context)
}

/** Sets the folder that the file being edited is in, which its imports start from. */
export function setLspFolder(folder: string): void {
  getClient()
  server?.setFolder(SCAMPER_DOC_URI, folder)
}

/**
 * Underlines an error that running `src` reported in the file being edited, for
 * as long as the file reads that way (#43).
 */
export function addRuntimeError(src: string, e: ScamperError): void {
  getClient()
  server?.addRuntimeError(SCAMPER_DOC_URI, src, e)
}

export function clearRuntimeErrors(): void {
  server?.clearRuntimeErrors(SCAMPER_DOC_URI)
}

/**
 * Has the file being edited analysed as it is now: an edit reaches the server only
 * after a moment, and an edit of a file that it imports not at all.
 * @returns a promise that is fulfilled once the code problems are up to date
 */
export async function updateCodeProblems(): Promise<void> {
  client?.sync()
  await server?.analyzeAgain(SCAMPER_DOC_URI)
}
