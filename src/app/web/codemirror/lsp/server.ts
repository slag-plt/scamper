import type {
  CompletionItem,
  CompletionParams,
  DefinitionParams,
  Diagnostic,
  DidChangeTextDocumentParams,
  DidCloseTextDocumentParams,
  DidOpenTextDocumentParams,
  DocumentHighlight,
  DocumentHighlightParams,
  Hover,
  HoverParams,
  InitializeResult,
  Location,
  ReferenceParams,
  ServerCapabilities,
  SignatureHelp,
  SignatureHelpParams,
  TextDocumentContentChangeEvent,
} from 'vscode-languageserver-protocol'
import { rangeToString, type Range, type ScamperError } from '../../../../lpm'
import { isPlaceable, type ScamperDiagnostic } from '../../../../scheme/diagnostic'
import { hoverAt } from './hover'
import { completionsFor } from './completion'
import { signatureHelpAt } from './signature'
import { definitionAt } from './definition'
import { referencesAt } from './references'
import { documentHighlightsAt } from './highlight'
import { analyze, runtimeDiagnostic, toLspDiagnostic } from './diagnostics'
import {
  computeLineStarts,
  positionToOffset,
  rangeFromOffsets,
} from './positions'

/** A document tracked by the server, with line starts cached for position math. */
interface TrackedDoc {
  version: number
  text: string
  lineStarts: number[]
  /**
   * Source this document is analysed *inside*, or '' for a document that
   * stands alone.
   *
   * A REPL cell is one form typed against a program it cannot see: the file it
   * was seeded from and the entries before it (#399). Without that in front of
   * it, `(sq 5)` is an unbound name rather than a call.
   */
  context: string
  /** The folder that the program is in, where its imports are looked up (#570). */
  folder: string
  /** What analysing the text found, once it has been asked for. */
  found?: Promise<ScamperDiagnostic[]>
}

/**
 * The client asking on its own, off a typed trigger character -- LSP's
 * `SignatureHelpTriggerKind.TriggerCharacter`.
 */
const TRIGGER_CHARACTER = 2

/** What the application tells the server about itself. */
export interface ScamperLanguageServerConfig {
  /**
   * Whether a signature-help request the client made off its own bat -- from a
   * typed `(` or space -- should be answered (#449). Asked per request, so the
   * menu item takes effect at once. An explicitly invoked request, and one
   * keeping an open tooltip up to date, are answered regardless.
   */
  automaticSignatureHelp?: () => boolean
  /**
   * Called with what the analysis of a document found, each time that it is done,
   * and with nothing once the document closes. What running it reported is left out.
   */
  onAnalysis?: (uri: string, found: readonly ScamperDiagnostic[]) => void
}

/** JSON-RPC error codes. */
const METHOD_NOT_FOUND = -32601
const INTERNAL_ERROR = -32603

/**
 * An in-process LSP server backed directly by Scamper's language services.
 * It answers the subset of the protocol the CodeMirror LSP client needs,
 * synchronously on the main thread -- no worker, wasm, or socket. Messages
 * are bare JSON-RPC strings (no LSP headers); responses are pushed back out
 * through the {@link setSend} callback.
 */
export class ScamperLanguageServer {
  private readonly docs = new Map<string, TrackedDoc>()
  private send: (message: string) => void = () => {
    /* replaced by the transport via setSend */
  }

  /**
   * The source each document is analysed inside, by URI.
   *
   * Kept apart from `docs` because it is set by the application rather than by
   * the protocol, and can arrive before the client opens the document.
   */
  private readonly contexts = new Map<string, string>()

  /** The folder of each document, by URI, kept apart for the same reason. */
  private readonly folders = new Map<string, string>()

  /**
   * What running each document last reported, by URI: the source that ran, and
   * its errors by place, so that a repeating error is kept once.
   */
  private readonly runs = new Map<
    string,
    { src: string; errors: Map<string, ScamperError & { range: Range }> }
  >()

  /** Whether an unprompted signature-help request is answered -- see the config. */
  private readonly automaticSignatureHelp: () => boolean

  private readonly onAnalysis: ScamperLanguageServerConfig['onAnalysis']

  constructor(config: ScamperLanguageServerConfig = {}) {
    this.automaticSignatureHelp = config.automaticSignatureHelp ?? (() => true)
    this.onAnalysis = config.onAnalysis
  }

  /**
   * Sets the source `uri` is analysed inside: what precedes it, as though the
   * two were one program. Called in process rather than over the protocol,
   * which has no notion of it.
   *
   * A trailing newline is added where one is missing, so the document always
   * starts on a line of its own.
   */
  setContext(uri: string, context: string): void {
    const framed =
      context.length === 0 || context.endsWith('\n') ? context : `${context}\n`
    const first = !this.contexts.has(uri)
    this.contexts.set(uri, framed)
    const doc = this.docs.get(uri)
    if (doc !== undefined) {
      doc.context = framed
      // A document that is only now becoming a cell may already be showing
      // diagnostics from before, and nothing will publish for it again --
      // leaving the last squiggle stuck to it. Clear them on the way past.
      if (first) {
        this.notify('textDocument/publishDiagnostics', {
          uri,
          version: doc.version,
          diagnostics: [],
        })
      }
    }
  }

  /** Sets the folder that `uri` is in. Called in process, as setContext is. */
  setFolder(uri: string, folder: string): void {
    this.folders.set(uri, folder)
    const doc = this.docs.get(uri)
    if (doc === undefined || doc.folder === folder) return
    this.docs.set(uri, { ...doc, folder, found: undefined })
    this.publishDiagnostics(uri)
  }

  /**
   * Analyses `uri` again, as the files that it imports can have changed.
   * @returns a promise that is fulfilled once `onAnalysis` has been called
   */
  async analyzeAgain(uri: string): Promise<void> {
    const doc = this.docs.get(uri)
    if (doc === undefined) return
    doc.found = this.analyze(uri, doc)
    this.publishDiagnostics(uri)
    await doc.found
  }

  /**
   * Adds an error that running `src` reported to the diagnostics of `uri`, for
   * as long as the document reads that way (#43). Called in process, as
   * setContext is. An error that is not at a place in the document is left out.
   */
  addRuntimeError(uri: string, src: string, e: ScamperError): void {
    if (e.phase !== 'Runtime' || !isPlaceable(e)) return
    let run = this.runs.get(uri)
    if (run?.src !== src) {
      run = { src, errors: new Map() }
      this.runs.set(uri, run)
    }
    const place = rangeToString(e.range)
    if (run.errors.has(place)) return
    run.errors.set(place, e)
    this.publishDiagnostics(uri)
  }

  /** Takes away what addRuntimeError has added to `uri`. */
  clearRuntimeErrors(uri: string): void {
    if (this.runs.delete(uri)) this.publishDiagnostics(uri)
  }

  /** Registers the callback used to deliver responses/notifications to the client. */
  setSend(send: (message: string) => void): void {
    this.send = send
  }

  /** Dispatches a single incoming JSON-RPC message. */
  handle(message: string): void {
    let parsed: unknown
    try {
      parsed = JSON.parse(message)
    } catch {
      return
    }
    if (typeof parsed !== 'object' || parsed === null) {
      return
    }
    const msg = parsed as {
      id?: number | string | null
      method?: string
      params?: unknown
    }
    // We only ever receive requests and notifications (we never send requests
    // to the client), so anything without a method is a stray we can ignore.
    if (typeof msg.method !== 'string') {
      return
    }
    if (msg.id !== undefined && msg.id !== null) {
      this.handleRequest(msg.id, msg.method, msg.params)
    } else {
      this.handleNotification(msg.method, msg.params)
    }
  }

  private handleRequest(
    id: number | string,
    method: string,
    params: unknown,
  ): void {
    switch (method) {
      case 'initialize':
        this.respond(id, this.initializeResult())
        break
      case 'shutdown':
        this.respond(id, null)
        break
      case 'textDocument/hover':
        this.respondAsync(id, this.hover(params as HoverParams))
        break
      case 'textDocument/completion':
        this.respondAsync(id, this.completion(params as CompletionParams))
        break
      case 'textDocument/signatureHelp':
        this.respondAsync(id, this.signatureHelp(params as SignatureHelpParams))
        break
      case 'textDocument/definition':
        this.respondAsync(id, this.definition(params as DefinitionParams))
        break
      case 'textDocument/references':
        this.respondAsync(id, this.references(params as ReferenceParams))
        break
      case 'textDocument/documentHighlight':
        this.respondAsync(
          id,
          this.documentHighlight(params as DocumentHighlightParams),
        )
        break
      default:
        this.respondError(id, METHOD_NOT_FOUND, `Method not found: ${method}`)
    }
  }

  private handleNotification(method: string, params: unknown): void {
    switch (method) {
      case 'textDocument/didOpen':
        this.didOpen(params as DidOpenTextDocumentParams)
        break
      case 'textDocument/didChange':
        this.didChange(params as DidChangeTextDocumentParams)
        break
      case 'textDocument/didClose':
        this.didClose(params as DidCloseTextDocumentParams)
        break
      // `initialized`, `exit`, `$/setTrace`, `$/cancelRequest`, etc. need no action.
    }
  }

  private initializeResult(): InitializeResult {
    const capabilities: ServerCapabilities = {
      // Full sync: each change carries the whole document (see didChange).
      textDocumentSync: 1,
      hoverProvider: true,
      completionProvider: { resolveProvider: false },
      signatureHelpProvider: { triggerCharacters: ['(', ' '] },
      definitionProvider: true,
      referencesProvider: true,
      documentHighlightProvider: true,
    }
    return { capabilities, serverInfo: { name: 'scamper-lsp', version: '0.1.0' } }
  }

  private async hover(params: HoverParams): Promise<Hover | null> {
    const doc = this.docs.get(params.textDocument.uri)
    if (doc === undefined) {
      return null
    }
    const f = frame(doc)
    const offset = positionToOffset(params.position, doc.lineStarts, doc.text.length)
    const isLinted = !this.contexts.has(params.textDocument.uri)
    const result = await hoverAt(f.src, f.in(offset), f.folder, isLinted)
    if (result === null) {
      return null
    }
    return {
      contents: result.contents,
      range: f.range(result.from, result.to),
    }
  }

  private async completion(params: CompletionParams): Promise<CompletionItem[]> {
    const doc = this.docs.get(params.textDocument.uri)
    if (doc === undefined) {
      return []
    }
    const f = frame(doc)
    const offset = positionToOffset(params.position, doc.lineStarts, doc.text.length)
    return completionsFor(f.src, f.in(offset), f.range, f.folder)
  }

  private async signatureHelp(params: SignatureHelpParams): Promise<SignatureHelp | null> {
    const doc = this.docs.get(params.textDocument.uri)
    if (doc === undefined) {
      return null
    }
    // A trigger character is the client asking on its own, off a typed `(` or
    // space; anything else is the person asking, or an already-open tooltip
    // following the caret, and is answered whatever the preference says.
    const context = params.context
    const unprompted =
      context?.triggerKind === TRIGGER_CHARACTER && !context.isRetrigger
    if (unprompted && !this.automaticSignatureHelp()) {
      return null
    }
    const f = frame(doc)
    const offset = positionToOffset(params.position, doc.lineStarts, doc.text.length)
    return signatureHelpAt(f.src, f.in(offset), f.folder)
  }

  private async definition(params: DefinitionParams): Promise<Location | null> {
    const doc = this.docs.get(params.textDocument.uri)
    if (doc === undefined) {
      return null
    }
    const f = frame(doc)
    const offset = positionToOffset(params.position, doc.lineStarts, doc.text.length)
    const span = await definitionAt(f.src, f.in(offset), f.folder)
    // A definition in the context is real but unreachable: it lives in a
    // document the client does not have open, so there is nowhere to jump to.
    if (span === null || f.inContext(span.from)) {
      return null
    }
    return {
      uri: params.textDocument.uri,
      range: f.range(span.from, span.to),
    }
  }

  private async references(params: ReferenceParams): Promise<Location[]> {
    const doc = this.docs.get(params.textDocument.uri)
    if (doc === undefined) {
      return []
    }
    const f = frame(doc)
    const offset = positionToOffset(params.position, doc.lineStarts, doc.text.length)
    const spans = await referencesAt(f.src, f.in(offset), f.folder)
    return spans
      .filter((span) => !f.inContext(span.from))
      .map((span) => ({
        uri: params.textDocument.uri,
        range: f.range(span.from, span.to),
      }))
  }

  private async documentHighlight(
    params: DocumentHighlightParams,
  ): Promise<DocumentHighlight[]> {
    const doc = this.docs.get(params.textDocument.uri)
    if (doc === undefined) {
      return []
    }
    const f = frame(doc)
    const offset = positionToOffset(params.position, doc.lineStarts, doc.text.length)
    const highlights = await documentHighlightsAt(f.src, f.in(offset), f.folder)
    return highlights
      .filter((h) => !f.inContext(h.from))
      .map((h) => ({
        range: f.range(h.from, h.to),
        // DocumentHighlightKind: Write (3) = the binder, Read (2) = a use.
        kind: h.write ? 3 : 2,
      }))
  }

  private didOpen(params: DidOpenTextDocumentParams): void {
    const { uri, text, version } = params.textDocument
    this.docs.set(
      uri,
      track(text, version, this.contexts.get(uri) ?? '', this.folders.get(uri) ?? ''),
    )
    this.publishDiagnostics(uri)
  }

  private didChange(params: DidChangeTextDocumentParams): void {
    const existing = this.docs.get(params.textDocument.uri)
    if (existing === undefined) {
      return
    }
    let text = existing.text
    for (const change of params.contentChanges) {
      text = applyChange(text, change)
    }
    this.docs.set(
      params.textDocument.uri,
      track(text, params.textDocument.version, existing.context, existing.folder),
    )
    this.publishDiagnostics(params.textDocument.uri)
  }

  /** Analyses `doc`, and passes on what that found if it is still the newest. */
  private analyze(uri: string, doc: TrackedDoc): Promise<ScamperDiagnostic[]> {
    const analysis = analyze(doc.text, doc.folder).then((found) => {
      if (this.docs.get(uri)?.found === analysis) this.onAnalysis?.(uri, found)
      return found
    })
    return analysis
  }

  /** Computes diagnostics for a document and pushes them to the client. */
  private publishDiagnostics(uri: string): void {
    const doc = this.docs.get(uri)
    if (doc === undefined) {
      return
    }
    // A document with a context is a cell being typed (#399), and a cell is
    // unclosed for most of the time it is being written: squiggles under every
    // keystroke would say nothing except "you are not finished". What it is
    // worth being told is what running it says, which is what the REPL shows
    // under the entry.
    //
    // Keyed off having a context at all, not off the context being non-empty:
    // a REPL opened on an empty file starts with nothing in front of it, and is
    // no more worth linting for that.
    if (this.contexts.has(uri)) {
      return
    }
    const { text, lineStarts, version } = doc
    doc.found ??= this.analyze(uri, doc)
    void doc.found.then((problems) => {
      const found = problems.map((d) => toLspDiagnostic(d, text, lineStarts))
      // Read here rather than above, so that the last to be sent is up to date.
      const run = this.runs.get(uri)
      const errors = run?.src === text ? [...run.errors.values()] : []
      const diagnostics = [
        ...found,
        // What the analysis had already found there, such as an undefined
        // variable, is not said twice.
        ...errors
          .map((e) => runtimeDiagnostic(e, text, lineStarts))
          .filter((r) => !found.some((d) => isSameRange(d.range, r.range))),
      ]
      this.notify('textDocument/publishDiagnostics', { uri, version, diagnostics })
    })
  }

  private notify(method: string, params: unknown): void {
    this.send(JSON.stringify({ jsonrpc: '2.0', method, params }))
  }

  private didClose(params: DidCloseTextDocumentParams): void {
    this.docs.delete(params.textDocument.uri)
    this.onAnalysis?.(params.textDocument.uri, [])
  }

  private respond(id: number | string, result: unknown): void {
    this.send(JSON.stringify({ jsonrpc: '2.0', id, result }))
  }

  /** Responds once [result] settles; a rejection becomes a JSON-RPC error. */
  private respondAsync(id: number | string, result: Promise<unknown>): void {
    result.then(
      (value) => {
        this.respond(id, value)
      },
      (err: unknown) => {
        this.respondError(id, INTERNAL_ERROR, err instanceof Error ? err.message : String(err))
      },
    )
  }

  private respondError(
    id: number | string,
    code: number,
    message: string,
  ): void {
    this.send(JSON.stringify({ jsonrpc: '2.0', id, error: { code, message } }))
  }
}

function isSameRange(a: Diagnostic['range'], b: Diagnostic['range']): boolean {
  return (['start', 'end'] as const).every(
    (k) => a[k].line === b[k].line && a[k].character === b[k].character,
  )
}

function track(text: string, version: number, context: string, folder: string): TrackedDoc {
  return { version, text, lineStarts: computeLineStarts(text), context, folder }
}

/**
 * How a document's own offsets relate to the source it is analysed inside.
 *
 * The context goes in front, so the two coordinate systems differ by a single
 * shift: every offset the analysis hands back has to come home again, and
 * anything that lands short of the document belongs to the context and is not
 * this document's to report.
 */
function frame(doc: TrackedDoc) {
  const shift = doc.context.length
  return {
    /** What the analysis sees: the context, then the document. */
    src: doc.context + doc.text,
    folder: doc.folder,
    /** A document offset, as the analysis sees it. */
    in: (offset: number) => offset + shift,
    /** Whether an analysed offset lands in the context rather than here. */
    inContext: (offset: number) => offset < shift,
    /** An analysed span, as a range in the document. */
    range: (from: number, to: number) =>
      rangeFromOffsets(from - shift, to - shift, doc.lineStarts),
  }
}

/**
 * Applies one content change. We advertise Full sync, so changes normally
 * carry the whole document; the incremental (ranged) branch is a defensive
 * fallback in case a client sends one anyway.
 */
function applyChange(text: string, change: TextDocumentContentChangeEvent): string {
  if ('range' in change) {
    const lineStarts = computeLineStarts(text)
    const from = positionToOffset(change.range.start, lineStarts, text.length)
    const to = positionToOffset(change.range.end, lineStarts, text.length)
    return text.slice(0, from) + change.text + text.slice(to)
  }
  return change.text
}
