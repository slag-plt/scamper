<script setup lang="ts">
import {
  computed,
  nextTick,
  onMounted,
  onUnmounted,
  provide,
  ref,
  shallowRef,
  watch,
} from 'vue'
import { announceAccountChange, onAccountChange } from '../account-change'
import {
  firstConfig,
  LEGACY_CONFIG_FILENAME,
  readStoredConfig,
  writeStoredConfig,
  type Config,
} from '../ide-config'
import NewsMark from './NewsMark.vue'
import PanelDock from './PanelDock.vue'
import PanelFrame from './PanelFrame.vue'
import IdeSidebar from './IdeSidebar.vue'
import { showHiddenFiles } from '../file-prefs'
import {
  loadProjectPrefs,
  noteRecentFile,
  openFolders,
  recentFiles as recentNames,
  setFoldersOpen,
} from '../project-prefs'
import { formatMode } from '../editor-prefs'
import { FormatModeKey } from '../../../scheme/ast-components/format-mode'
import IdeMenuBar from './IdeMenuBar.vue'
import TraceWindow from './TraceWindow.vue'
import ReplWindow from './ReplWindow.vue'
import AstWindow from './AstWindow.vue'
import ValuesWindow from './ValuesWindow.vue'
import DebugConsole from './DebugConsole.vue'
import EnvironmentWindow from './EnvironmentWindow.vue'
import IdeHeader from './IdeHeader.vue'
import NoticeBar from '../../shared/NoticeBar.vue'
import ResultsPane from './ResultsPane.vue'
import CodeProblems from './CodeProblems.vue'
import CodeMirrorEditor from './CodeMirrorEditor.vue'
import IdeStatusBar from './IdeStatusBar.vue'
import OtherTab from './OtherTab.vue'
import StartHere from './StartHere.vue'
import example from '../example.scm?raw'
import type { CursorStatus } from '../codemirror/enclosing-form'
import { provideEditor } from '../composables/editor-context'
import type { ResultsPaneType } from '../composables/use-results-pane'
import { provideScamperSession } from '../composables/use-scamper-session'
import {
  useLiveEvaluation,
  type LiveStatus,
} from '../composables/use-live-evaluation'
import { useExampleChecks } from '../composables/use-example-checks'
import { useOneTab } from '../composables/use-one-tab'
import { canStepEntry, useRepl, type ReplEntry } from '../composables/use-repl'
import { useSyntaxTree } from '../composables/use-syntax-tree'
import { useValues } from '../composables/use-values'
import { useDebugConsole } from '../composables/use-debug-console'
import { useEnvironment } from '../composables/use-environment'
import { describeProblems, useRunAnnouncer } from '../composables/use-run-announcer'
import { useCodeProblems } from '../composables/use-code-problems'
import { codeProblems } from '../code-problems'
import { checkExamples, liveEvaluation, traceStepLimit } from '../run-prefs'
import { useOffPage } from '../composables/use-off-page'
import { useOutputNews } from '../composables/use-output-news'
import { providePanels } from '../composables/use-panels'
import type { PanelId } from '../panel-layout'
import Scamper from '../../../scamper'
import type { Range, Value } from '../../../lpm'
import { SimpleErrorChannel } from '../../../lpm/output/simple-error'
import type { OpenFile } from '../../../live/open-file'
import type { LiveDocument } from '../live-document'
import { LiveFiles, MissingCodeError } from '../live-files'
import * as FS from '../../../fs'
import { BROWSER_SCRATCH, BrowserProjects } from '../../../fs/browser-projects'
import { ServerProjects } from '../../../fs/server-projects'
import { problemWithName, splitName, withSuffix } from '../file-names'
import {
  FOLDER_FILE,
  filesInside,
  foldersOf,
  isFolder,
  isFolderFile,
  isInside,
  movedWith,
  placesFor,
  visibleFolders,
  type DrawerItem,
} from '../folders'
import {
  FileEntry,
  baseName,
  extensionOf,
  fileKindOf,
  folderOf,
  isBinaryName,
  isHiddenName,
  isImageName,
  isUserFile,
  nameIn,
  refuseNameClash,
  type Bytes,
} from '../../../fs/fs'
import { download } from '../../shared/download'
import { findText } from '../file-search'
import { FileSession, UnsavedEditsError } from '../file-session'
import { withOpenFile } from '../with-open-file'
import { archiveFilename, buildArchive } from '../archive'
import ModalHost from './ModalHost.vue'
import {
  allModalsAnswered,
  modalAlert,
  modalChoice,
  modalConfirm,
  modalPrompt,
} from '../composables/use-modals'
import PatchNotesModal from './PatchNotesModal.vue'
import PreferencesModal from './PreferencesModal.vue'
import FileHistoryModal from './FileHistoryModal.vue'
import ShareDialog from './ShareDialog.vue'
import ShareFileDialog from './ShareFileDialog.vue'
import SignInModal from './SignInModal.vue'
import { restart, serverSession, usesServerFiles } from '../server-session'
import {
  addressToShare,
  addressWith,
  goToProject,
  leaveFor,
  PROJECTS_PAGE,
  takeFileToOpen,
  takeFileToShare,
  withLastProject,
} from '../page-project'
import { signInWithPassword, signOut, type AuthClient } from '../auth-client'
import { maySignOut } from '../signing-out'
import { isPrivate, whoHas } from '../in-words'
import { askForProjectName, NEW_PROJECT_PROMPT } from '../project-name'
import * as Connectivity from '../connectivity'
import type { ProjectEntry } from '../../../fs/projects'
import { isNotSignedIn, NotSignedInError } from '../../../fs/session'
import { isUnreachable } from '../../../fs/unreachable'
import { filesToShare, type FilesToShare } from '../files-to-share'
import {
  offerAgain,
  offerLocalProjects,
  sayWhatWasTaken,
  takeFilesAlong,
  type CopiedBefore,
  type ProjectId,
} from '../local-import'
import { bringBackToProject, UnsavedEdits, type Edits } from '../unsaved-edits'
import { oneAtATime } from '../turns'
import type { History, HistoryFile, SnapshotRef } from '../../../history'
import {
  compareVersions,
  NEXT_RELEASE,
  patchNotes,
  patchNotesFor,
  patchNotesSince,
  type PatchNote,
} from '../patch-notes'

// ---------- config ----------

const DEFAULT_CONFIG: Config = {
  lastOpenedFilename: null,
  lastVersionAccessed: '0.0.0',
  localFilesOffered: false,
}

const appVersion = `(${APP_VERSION})`

// ---------- mutable IDE state (non-reactive where not needed in template) ----

// Where the files are kept, and the same with the open file as it is in the editor.
let backend: FS.Backend | null = null
let fs: FS.t | null = null
// The project that they are of, and the others (#903).
let projects: BrowserProjects | ServerProjects = new BrowserProjects()
let fileHistory: History | null = null
let fileSession: FileSession | null = null
let config: Config = { ...DEFAULT_CONFIG }
let isLoadingFile = false
// Unsubscribes the connection watcher; null until the IDE mounts.
let stopWatchingConnection: (() => void) | null = null
let stopWatchingAccount: (() => void) | null = null

// ---------- reactive state ----------

const currentFile = ref<string | null>(null)
const isDirty = ref(false)
const files = ref<FileEntry[]>([])
const folders = ref<string[]>([])
// The project that has them, as it is in the list of all (#903).
const project = shallowRef<FS.OpenProject | null>(null)
const isViewOnly = computed(() => project.value?.role === 'view')
// Set while the dialog is open that says who has it.
const sharing = shallowRef<ServerProjects | null>(null)
/** The file of Scratch that the dialog is open for that makes a project of it. */
const fileToShare = shallowRef<{ filename: string; files: FilesToShare } | null>(null)
const isMovingToShare = ref(false)
// Whether a folder is being moved or deleted, file by file.
const isChangingFolder = ref(false)
// Recently opened files that aren't the one already open, and still exist: one can be
// renamed or deleted, also on another computer. A menu item that opens nothing would be
// worse than a shorter menu.
const recentFiles = computed(() =>
  recentNames.value.filter((name) =>
    name !== currentFile.value && files.value.some((file) => file.name === name)))
const isSidebarVisible = ref(true)

// The trace window: the statement being stepped, its reductions, and where in
// them the window is. Null until the Step button opens one.
const trace = ref<{
  source: string
  steps: Value[]
  truncated: boolean
} | null>(null)
const traceIndex = ref(0)
// Collecting a trace runs the program, which takes a moment on a long one.
const isCollectingTrace = ref(false)

// Narrower than this and a window floating over the code has nowhere to float,
// so the two share the pane through tabs instead. Measured on the pane rather
// than the viewport: opening the file drawer takes 250px off it, and that
// counts just as much as a smaller screen does.
const COMPACT_PANE_WIDTH = 700
const contentAreaRef = ref<HTMLElement | null>(null)
const isCompact = ref(false)
const isLoading = ref(true)
const loadingContent = ref('Loading Scamper...')
const cursorStatus = ref<CursorStatus>({ line: 1, column: 1, path: [], statement: null })
const canStep = computed(() => cursorStatus.value.statement !== null)
const patchNotesToShow = ref<PatchNote[]>([])
const showPatchNotes = ref(false)
/** Whether the preferences pane is showing (#497). */
const showPreferences = ref(false)
const showHistory = ref(false)
const historyFiles = ref<HistoryFile[]>([])
const historyFile = ref('')
const historySnapshots = ref<SnapshotRef[]>([])
const historyContents = ref<string | null>(null)
// The selected version's contents, fetched only when a version is picked. A
// history may hold hundreds of versions of a file; the browser needs one at a time.
const historySelected = ref<string | null>(null)

// ---------- signing in to the file server (#357) ----------

// Null where the deployment advertises no server, which is the common case and
// the one where none of this appears.
const fileServer = serverSession()
const signInMethods = fileServer?.methods ?? { password: false }
const hasServer = fileServer !== null
const canSignIn = signInMethods.password
// Whether *this tab's* files are the server's. A signed-out user on a
// server-backed deployment keeps their files in the browser, so the server
// going away costs them nothing and must not block anything.
const filesOnServer = usesServerFiles()
// Whether they are gone once this page is, in a window whose browser keeps none (#915).
const isInMemory = ref(false)
const connection = Connectivity.connection
// Only its owner shares a project, and that takes an account.
const canShare = computed(() => canSignIn && project.value?.role === 'owner')
const signedInAs = ref<string | null>(fileServer?.user?.email ?? null)
const showSignIn = ref(false)
const arePanelsOff = useOffPage(showSignIn, contentAreaRef)
const signInNote = computed(() =>
  isInMemory.value && files.value.length > 0
    ? 'Scamper copies the files of this page into your account, without their earlier versions.'
    : undefined)
const signInBusy = ref(false)
// Set while the files that are only in this page are copied into the account.
const isCopying = ref(false)
const signInError = ref<string | null>(null)
// Set when a session ended mid-edit rather than the user asking to sign in.
// Dismissing then has to restart, because the file system this tab is holding
// answers 401 to everything and there is no way back to it without a session.
const sessionLapsed = ref(false)
// Why the last save of the open file failed, other than the two errors that
// `reportServerError` deals with. Null once a save has worked.
const saveProblem = ref<{ filename: string; reason: string } | null>(null)
// How the open file is doing, as far as it has text.
const fileStatus = ref<Pick<OpenFile, 'access' | 'state' | 'others'> | null>(null)
// The files of the server, edited live (#902).
let liveFiles: LiveFiles | null = null
// Whether this network lets no live connection through, although the server answers.
const isCutOff = ref(false)
// Edits that are not on the server yet, kept in this browser too (#363).
const unsavedEdits = filesOnServer
  ? new UnsavedEdits(fileServer?.user?.id ?? '')
  : null

// ---------- editor context + child component refs ----------

// The output and step panes lay a trace out with the setting the reformat
// command uses, so a file and a trace can never disagree (see format-mode.ts).
provide(FormatModeKey, formatMode)

const editor = provideEditor()
const resultsRef = shallowRef<ResultsPaneType | null>(null)

// ---------- example checks (#374) ----------

const examples = useExampleChecks()

// The Debug Console: what the program and the REPL probe (#784). When that
// opens it, the output stays in front.
const debugConsole = useDebugConsole(() => { panels.placeBehind('debug', 'output') })

// ---------- the REPL (#399) ----------

// Scratch work beside the file: seeded from it once, its own program after
// that. Declared here, above the panels, because whether the REPL panel exists
// at all is whether a session is open.
const repl = useRepl(debugConsole.print)

// The syntax tree panel: a snapshot of the file's AST, taken when asked for.
// Like the REPL, the panel exists only while there is a snapshot to show.
const syntaxTree = useSyntaxTree()

// The Values panel: every value an expression took, recorded when asked for.
const values = useValues()

// The environment panel: what the last run defined. Unlike the syntax tree it
// follows the runs, so it is fed from the session below, panel open or not.
const environment = useEnvironment()

/** @returns the folder that the open file is in, where its imports are (#570) */
function openFolder(): string {
  return folderOf(currentFile.value ?? '')
}

const announcer = useRunAnnouncer(() => resultsRef.value?.display?.totalSends ?? 0)
const { said } = announcer
// Of the last run, which can be over before whoever started it goes on.
let isRunAutomatic = false

const session = provideScamperSession(resultsRef, {
  editor,
  folder: openFolder,
  onRunScheduled: (src) => {
    // An edit made while the program was being compiled is not in the output.
    isDirty.value = editor().getDoc() !== src
    isRunAutomatic = isLiveRunStarting
  },
  // Examples are checked once the run they are about is over (issue #374), so
  // they inherit live evaluation's "a moment after you stop typing" rather
  // than adding a timer of their own.
  onRunSettled: (src, env) => {
    void examples.runChecks(src, openFolder())
    // A program that does not compile leaves the last drawing up: mid-edit,
    // live evaluation meets one at almost every keystroke.
    if (env !== undefined) {
      environment.record(env)
      announcer.end(isRunAutomatic)
    }
    if (!isRunAutomatic) void updateProblems(env === undefined)
  },
  onError: (src, e) => {
    announcer.noteError(e)
    // What the program left running, such as a timer, can fail once the IDE has closed.
    if (isEditorLoaded()) editor().addRuntimeError(src, e)
  },
  onProbe: debugConsole.print,
  onReset: () => {
    announcer.begin()
    editor().clearRuntimeErrors()
    debugConsole.clear()
  },
  onStopped: () => { announcer.say('Stopped') },
})

// ---------- what the compiler says ----------

const problemsPane = useCodeProblems({
  cursorLine: computed(() => cursorStatus.value.line),
  resize: (change) => {
    void editor().keepCursorInView(() => {
      change()
      return nextTick()
    })
  },
  onShown: (problems) => { announcer.say(describeProblems(problems)) },
})

/**
 * Has the open file checked again for someone who has run it, since a file that it
 * imports can have changed.
 * @param isShown whether to show what is wrong, as nothing could run
 */
async function updateProblems(isShown: boolean) {
  if (!isEditorLoaded()) return
  await editor().updateCodeProblems()
  if (!isShown || session.failure.value === null) return
  // On a small screen, the output may be in front of it.
  panels.reveal('editor')
  problemsPane.showForRun()
}

// The marks are drawn from whatever the last sweep found; an empty list is how
// they are cleared.
watch(examples.outcomes, (outcomes) => {
  if (!isEditorLoaded()) return
  editor().setExampleMarks(outcomes)
})

// Turning it off should take the marks away rather than leave the last sweep's
// on screen; turning it on checks the file as it stands.
watch(checkExamples, (on) => {
  if (on) {
    void examples.runChecks(editor().getDoc(), openFolder())
  } else {
    examples.cancel()
  }
})

// ---------- live evaluation (#378) ----------

/**
 * True while a run that live evaluation started is being scheduled (#378).
 *
 * A run nobody asked for fills the output pane without bringing it forward: on
 * the tabbed layout that would take the person off the code they are in the
 * middle of writing, and a window they minimized should stay minimized. A run
 * they *did* ask for still reveals it, which is the watcher further down.
 */
let isLiveRunStarting = false

const live = useLiveEvaluation({
  run: async () => {
    isLiveRunStarting = true
    try {
      await session.execute({ isAutomatic: true })
      // Held until the reveal watcher has seen this run, since that is what
      // the flag is there to tell it.
      await nextTick()
    } finally {
      isLiveRunStarting = false
    }
  },
  currentRunId: () => session.currentRun.value,
  // A run of its own would tear down the one the trace is collecting, and
  // there is nothing to run before a file is open or while one is loading.
  canRun: () =>
    // What someone types there is not for a program, see `showSignInDialog`.
    !showSignIn.value &&
    currentFile.value !== null &&
    // Only a Scamper program runs: a text file is not a program, and a binary
    // one never reaches the editor at all (#385).
    fileKindOf(currentFile.value) === 'scamper' &&
    !isLoadingFile &&
    !isCollectingTrace.value &&
    isEditorLoaded(),
  timeOut: (limitMs) => {
    session.timeOutRun(limitMs)
    announcer.say(`Stopped after ${(limitMs / 1000).toString()} seconds`)
  },
})

// Turning it on should show something rather than waiting for the next
// keystroke, so the file runs at once; turning it off drops a run the last
// keystroke had scheduled. `runNow` refuses by itself where a run cannot
// happen, so there is nothing to check here.
watch(liveEvaluation, (on) => {
  if (on) {
    void live.runNow()
  } else {
    live.cancel()
  }
})

let hasMissedEdit = false

// An edit made while a trace was being collected found the gate shut, and
// nothing schedules a run twice: the trace finishing is the moment that edit
// can have the run it never got. Treated as an edit landing now rather than run
// outright, so it still coalesces with typing that is still going on.
watch(isCollectingTrace, (collecting) => {
  if (!collecting && hasMissedEdit) live.noteEdit()
  hasMissedEdit = false
})

/**
 * What the header's Run control shows about live evaluation.
 *
 * "Running" is the live run's id still being the run in flight, rather than
 * anything the composable is told: a live run that ends on its own tells it
 * nothing, and a *manual* run started in between must not be animated as a
 * live one.
 */
const liveStatus = computed<LiveStatus>(() => {
  if (!liveEvaluation.value) return 'off'
  const liveRun = live.liveRunId.value
  if (liveRun !== null && session.currentRun.value === liveRun) return 'running'
  return live.pending.value ? 'pending' : 'idle'
})

/** What each panel is called, wherever it needs a name. */
const panelLabels: Record<PanelId, string> = {
  editor: 'Source',
  output: 'Output',
  values: 'Values',
  debug: 'Debug Console',
  trace: 'Step',
  repl: 'REPL',
  ast: 'Syntax Tree',
  env: 'Environment',
}

/**
 * Beyond the code and the output, a panel exists only once it has been asked
 * for, or in the debug console's case, printed to.
 */
const presentPanels = computed<PanelId[]>(() => [
  'editor',
  'output',
  ...(values.snapshot.value === null ? [] : (['values'] as const)),
  ...(debugConsole.isOpen.value ? (['debug'] as const) : []),
  ...(trace.value === null ? [] : (['trace'] as const)),
  ...(repl.session.value === null ? [] : (['repl'] as const)),
  ...(syntaxTree.snapshot.value === null ? [] : (['ast'] as const)),
  ...(environment.isOpen.value ? (['env'] as const) : []),
])

const panels = providePanels({ isCompact, present: presentPanels })

const outputNews = useOutputNews(
  () => resultsRef.value?.results,
  () => panels.isShown('output'),
)

/** True when the REPL is on screen, so that its button reloads it (#831). */
const isReplInView = computed(
  () => repl.session.value !== null && panels.isShown('repl'),
)

/**
 * Float/Dock for each panel, for the View menu.
 *
 * Every panel has these on its own chrome too -- a floating one on its title
 * bar, a tabbed one on its slot's strip. A panel alone in its slot has
 * neither, which in the default arrangement is both the code and the output,
 * so the menu is the surface that can always reach all three.
 *
 * Empty while the pane is compact: everything is tabbed there by necessity, and
 * offering to float something that cannot float would be a lie.
 */
const panelPlacement = computed(() =>
  isCompact.value
    ? []
    : presentPanels.value.map((id) => ({
        label: panelLabels[id],
        floating: panels.effective.value.placement[id].kind === 'floating',
        toggle: () => {
          if (panels.effective.value.placement[id].kind === 'floating') {
            panels.dock(id)
          } else {
            panels.float(id)
          }
          panels.focusPanel(id)
        },
      })),
)

// Running with the output tucked away would show the person nothing at all, so
// starting a run brings the window back. One verb for both layouts: floating,
// it un-minimizes and raises; tabbed, fronting the panel *is* selecting its
// tab. This used to have to branch on isCompact.
//
// A live run is the exception -- see `isLiveRunStarting`.
watch(
  () => session.currentRun.value,
  (run) => {
    if (run !== null && !isLiveRunStarting) panels.reveal('output')
  },
)

// Arriving at the tabbed layout, start on the code: that is what someone came
// to write, and unlike the floating window the output would otherwise be
// covering all of it. Something already running is the exception.
watch(isCompact, (compact) => {
  if (compact && session.currentRun.value === null) panels.reveal('editor')
})

/**
 * The floating windows currently tucked away, for the taskbar to offer back.
 * Every minimizable window belongs here -- one that minimizes with nothing
 * listing it has simply vanished.
 */
const minimizedWindows = computed(() =>
  panels.minimized.value.map((id) => ({ id, label: panelLabels[id] })),
)

/** Brings a minimized window back, without disturbing the others. */
function restoreWindow(id: PanelId) {
  panels.reveal(id)
  // The taskbar button just clicked is the thing that disappears, so focus has
  // to be handed to the window it restored.
  panels.focusPanel(id)
}

/**
 * Opens the trace window on the statement at the cursor.
 *
 * The whole program runs to get there -- the statement usually leans on what
 * the ones before it defined -- but only its own reductions are kept.
 */
async function handleStepStatement() {
  const { statement } = cursorStatus.value
  if (isCollectingTrace.value || !isEditorLoaded() || statement === null) return
  if (!(await requireServer('Stepping a statement'))) return
  isCollectingTrace.value = true
  try {
    const collected = await Scamper.getInstance().traceStatement({
      src: editor().getDoc(),
      folder: openFolder(),
      cursorLoc: statement,
      err: new SimpleErrorChannel(),
      maxSteps: traceStepLimit.value,
    })
    if (collected === null) {
      await modalAlert({
        title: 'Nothing to step',
        message:
          'The program does not compile yet. Fix that first, then step through ' +
          'this statement.',
      })
      return
    }
    trace.value = collected
    traceIndex.value = 0
    panels.reveal('trace')
  } catch (e) {
    reportError(e, 'Could not step that statement')
  } finally {
    isCollectingTrace.value = false
  }
}

/**
 * Opens the trace window on a REPL entry (#424).
 *
 * Unlike stepping in the editor, nothing has to be re-run to get there: an
 * entry is one statement, and it is replayed in the top level it was
 * originally evaluated in, which the entry has been holding since it ran. So a
 * name redefined at the prompt since does not change what the trace shows.
 */
async function handleStepReplEntry(entry: ReplEntry) {
  if (isCollectingTrace.value) return
  // The window offers this only where it applies, but the guard is what makes
  // the non-null environment below a fact rather than a hope.
  if (!canStepEntry(entry) || entry.env === null) return
  // Replaying the entry runs it again, and an entry can import -- which reaches
  // the file system, the server's when the files are.
  if (!(await requireServer('Stepping an entry'))) return
  isCollectingTrace.value = true
  try {
    const collected = await Scamper.getInstance().traceReplEntry({
      src: entry.source,
      env: entry.env,
      err: new SimpleErrorChannel(),
      maxSteps: traceStepLimit.value,
    })
    if (collected === null) {
      await modalAlert({
        title: 'Nothing to step',
        message: 'That entry has no statement to step through.',
      })
      return
    }
    trace.value = collected
    traceIndex.value = 0
    panels.reveal('trace')
  } catch (e) {
    reportError(e, 'Could not step that statement')
  } finally {
    isCollectingTrace.value = false
  }
}

/** Opens the preferences pane (#497). */
function handlePreferences() {
  showPreferences.value = true
}

/**
  * Opens the REPL on the file as it stands (#399), or reloads the one in view.
  *
  * The file runs first, for what it defines rather than what it prints, and the
  * session carries on from there. It is scratch work from that moment on: the
  * file can be edited, re-run, or closed without the REPL noticing, and nothing
  * typed into the REPL reaches the file.
  */
async function handleOpenRepl() {
  if (!isEditorLoaded()) return
  if (isReplInView.value && isRunnableFile.value) {
    // Raised too, since another window may be covering it.
    panels.reveal('repl')
    await handleReplRestart()
    return
  }
  // Minimized, or behind another tab: bring it forward rather than reload it,
  // since that would throw away a transcript nobody can see. The same goes for
  // a file that is not a program, which has nothing to reload it from.
  if (repl.session.value !== null) {
    panels.reveal('repl')
    panels.focusPanel('repl')
    return
  }
  // Running the file can reach the file system -- a local import, the file
  // library -- which is the server's when the files are.
  if (!(await requireServer('Opening a REPL'))) return
  panels.reveal('repl')
  try {
    await repl.open(currentFile.value, editor().getDoc())
  } catch (e) {
    reportError(e, 'Could not open a REPL')
    repl.close()
  }
}

/** Throws the transcript away and re-seeds from the file as it is now. */
async function handleReplRestart() {
  if (!isEditorLoaded()) return
  // Re-seeding runs the file again, so it reaches the file system exactly as
  // opening one does.
  if (!(await requireServer('Restarting a REPL'))) return
  try {
    await repl.open(currentFile.value, editor().getDoc())
  } catch (e) {
    reportError(e, 'Could not restart the REPL')
    repl.close()
  }
}

function handleReplClose() {
  repl.close()
  // As with the trace: the control that was clicked goes away with the panel.
  panels.focusPanel('editor')
}

/** The dock's tab strip closes by id, since most of the panels can be closed. */
function handlePanelClose(id: PanelId) {
  if (id === 'values') handleValuesClose()
  if (id === 'trace') handleTraceClose()
  if (id === 'repl') handleReplClose()
  if (id === 'ast') handleAstClose()
  if (id === 'env') handleEnvironmentClose()
  if (id === 'debug') handleDebugConsoleClose()
}

function handleTraceClose() {
  trace.value = null
  // Closing removes the control that was clicked -- the tab's × or the window's
  // -- along with the panel itself, so focus has to be handed somewhere. The
  // editor is where someone closing a trace is going back to.
  panels.focusPanel('editor')
}

// ---------- the values of an expression ----------

/** Shows every value of the highlighted expression, beside the output. */
function handleShowValues() {
  if (!isRunnableFile.value || !isEditorLoaded()) return
  void values.take(editor().getDoc(), editor().getQueriedRange(), openFolder())
  panels.reveal('values')
  panels.focusPanel('values')
}

function handleValuesClose() {
  values.close()
  // As with the trace: the control that was clicked goes away with the panel.
  panels.focusPanel('editor')
}

// The expression on show is underlined for as long as its values are current.
watch([values.snapshot, values.isStale], ([shown, isStale]) => {
  if (!isEditorLoaded()) return
  editor().markQueried(shown?.kind === 'values' && !isStale ? shown.range : null)
})

// ---------- the code an error is about ----------

function handleMarkError(range: Range | null) {
  if (isEditorLoaded()) editor().markError(range)
}

// ---------- the syntax tree ----------

/**
 * Opens the syntax tree panel on the file as it stands, or brings it forward
 * with a fresh snapshot if it is already open.
 */
function handleShowAst() {
  if (!isRunnableFile.value || !isEditorLoaded()) return
  syntaxTree.take(editor().getDoc())
  panels.reveal('ast')
  panels.focusPanel('ast')
}

function handleAstRefresh() {
  if (!isEditorLoaded()) return
  syntaxTree.take(editor().getDoc())
}

/**
 * Selects the code that a node of the syntax tree stands for, or that an error
 * in the output is about, and moves to it.
 */
function handleGoToCode(range: Range) {
  if (!isEditorLoaded()) return
  // A range's end is inclusive; a selection's is not.
  editor().selectRange(range.begin.idx, range.end.idx + 1)
  moveToEditor()
}

/** Selects the first place the open file has `text`, if it still has it. */
function selectText(text: string) {
  const at = findText(editor().getDoc(), text)
  if (at !== undefined) editor().selectRange(at.from, at.to)
}

function moveToEditor() {
  panels.reveal('editor')
  void nextTick(() => { editor().focus() })
}

function handleAstClose() {
  syntaxTree.close()
  // As with the trace: the control that was clicked goes away with the panel.
  panels.focusPanel('editor')
}

// ---------- the environment ----------

/** Opens the environment panel, or brings it forward if it is already open. */
function handleShowEnvironment() {
  if (!isRunnableFile.value) return
  environment.open()
  panels.reveal('env')
  panels.focusPanel('env')
}

function handleEnvironmentClose() {
  environment.close()
  // As with the trace: the control that was clicked goes away with the panel.
  panels.focusPanel('editor')
}

// ---------- the debug console ----------

/** Opens the debug console, or brings it forward if it is already open. */
function handleShowDebugConsole() {
  if (!isRunnableFile.value) return
  debugConsole.open()
  panels.reveal('debug')
  panels.focusPanel('debug')
}

function handleDebugConsoleClose() {
  debugConsole.close()
  // As with the trace: the control that was clicked goes away with the panel.
  panels.focusPanel('editor')
}

/**
 * Moves an open syntax tree onto the file that has just been opened: retaken
 * from it, or closed when it is not a program. A snapshot's ranges point into
 * the file it was taken of, so it cannot outlive that file.
 *
 * Called once the file has loaded rather than on every change of name, since
 * a rename or an upload passes through no file at all on its way.
 */
function moveAstToOpenFile() {
  if (syntaxTree.snapshot.value === null) return
  if (isRunnableFile.value && isEditorLoaded()) {
    syntaxTree.take(editor().getDoc())
  } else {
    syntaxTree.close()
  }
}

// ---------- file drawer ----------

/** Lists the files in the drawer. @returns all of them, also those it leaves out */
async function populateFileDrawer(): Promise<FileEntry[]> {
  if (!fs) throw new Error('FileSystem not initialized')
  const allFiles = await fs.getFileList()
  // Directories are never listed either way; "hidden" is only about the dotted
  // names an app keeps for itself (#178).
  files.value = showHiddenFiles.value
    ? allFiles.filter((entry) => !entry.isDirectory)
    : allFiles.filter(isUserFile)
  folders.value = showHiddenFiles.value ? foldersOf(allFiles) : visibleFolders(allFiles)
  return allFiles
}

/**
 * Lists the files again after something was done with them, here or somewhere else. That
 * is done whether or not they can be listed, so the list just stays as it was if they
 * cannot.
 */
const refreshFileDrawer = oneAtATime(async () => {
  try {
    await populateFileDrawer()
  } catch (e) {
    noteServerError(e)
  }
})

// Turning it on has to reveal what is already there, rather than waiting for
// the next thing that happens to repopulate the drawer.
watch(showHiddenFiles, () => {
  void refreshFileDrawer()
})

/**
 * Whether the open file is shown rather than edited: one Scamper keeps for itself
 * (#178), one that the server cannot edit as text, or any while {@link isCutOff}.
 */
const isCurrentFileReadOnly = computed(() =>
  fileStatus.value !== null && fileStatus.value.access !== 'edit')

/** What became of the open file's edits. Only said of those that go to a server. */
const saveState = computed(() => {
  if (!filesOnServer || fileStatus.value?.access !== 'edit') return null
  return saveProblem.value === null ? fileStatus.value.state : 'kept'
})

const CUT_OFF = 'This network lets no live connection through'

/** What to say of that, if there is anything. */
const cutOffNotice = computed(() => {
  if (!isCutOff.value || connection.value === 'offline') return undefined
  if (isViewOnly.value) return `${CUT_OFF}, so you do not see what others type until it does.`
  return fileStatus.value?.access === 'edit'
    ? `${CUT_OFF} at the moment. Your changes are kept in this browser, and saved once it ` +
        'does, or once you reload the page.'
    : `${CUT_OFF}, so files cannot be edited here. You can still read, run and download them. ` +
        'Another network may let one through.'
})

// ---------- the project ----------

/** Set once this page cannot go on with its project, and is left or loads again. */
let isProjectOver = false

/**
 * Asks who has the project by now, and what whoever is here may do with it. If they may
 * only look at it now, or are free to edit it, the page loads again.
 */
const refreshProject = oneAtATime(async () => {
  const before = project.value
  if (!filesOnServer || before === null || isProjectOver) return
  let now: FS.OpenProject | undefined
  try {
    now = await projects.find(before.id)
  } catch (e) {
    noteServerError(e)
    return
  }
  if (now === undefined) {
    isProjectOver = true
    await leaveLostProject(before)
  } else if ((now.role === 'view') !== isViewOnly.value) {
    isProjectOver = true
    const why = before.role === 'instructor'
      ? 'It is not in your lab any more.'
      : `${now.owner} has changed that.`
    const isKept = await keepLastEdits(`You can only look at ${now.name} now`, why)
    if (isKept) restartForAccount(true)
  } else {
    project.value = now
  }
})

/**
 * Keeps what was typed until now, which the project does not take any more.
 * @param title what became of the project, and `why`
 * @returns whether that worked. If not, it says so, and the editor has to stay open.
 */
async function keepLastEdits(title: string, why: string): Promise<boolean> {
  // It keeps them at once, before it tries to save.
  void saveCurrentFile()
  if (unsavedEdits?.isKeeping !== false) return true
  await modalAlert({
    title,
    message:
      `${why} Your last changes are not in it, and this browser has no room to keep ` +
      'them. Please copy them from the editor before you close this page.',
  })
  return false
}

/**
 * Leaves for the other projects, since whoever is here does not have this one any more.
 * What could not be saved in it goes to Scratch.
 */
async function leaveLostProject({ name, role, owner }: FS.OpenProject) {
  sharing.value = null
  const title = `You do not have ${name} any more`
  const why = role === 'owner'
    ? 'It was deleted, perhaps in another tab.'
    : role === 'instructor'
      ? 'It is not in your lab any more, or was deleted.'
      : `${owner} does not share it with you any more, or you have left it in another tab.`
  if (!(await keepLastEdits(title, why))) return
  // Closed rather than discarded, which would forget them.
  fileSession?.getOpenFile()?.close()
  unsavedEdits?.setAside()
  closeOpenFile()
  void modalAlert({ title, message: why })
  // Or they would be saved to the one that is gone.
  if (backend !== null) backend = { ...backend, project: undefined }
  await bringBackEdits()
  await allModalsAnswered()
  leaveFor(PROJECTS_PAGE, 'replace')
}

/** Asks how to share the project, or the open file if this is Scratch. */
async function handleShare() {
  if (project.value?.isScratch) {
    if (currentFile.value !== null) return handleShareFile(currentFile.value)
    return modalAlert({
      title: 'Share a file',
      message:
        'Scratch is only for you, and you share files out of it one by one. Open the file ' +
        'that you want to share, and click Share… again.',
    })
  }
  if (project.value === null || !(await requireServer('Sharing a project'))) return
  if (projects instanceof ServerProjects) sharing.value = projects
  else await signInToShare(project.value, project.value.name)
}

/** Asks how a file of Scratch becomes a project, which is what one can share. */
async function handleShareFile(filename: string) {
  if (project.value === null || !fs || !(await requireServer('Sharing a file'))) return
  if (!(projects instanceof ServerProjects)) {
    await signInToShare(project.value, baseName(filename))
    return
  }
  try {
    const here = fs
    const along = await filesToShare(
      filename, await here.getFileList(), (name) => here.loadFile(name))
    fileToShare.value = { filename, files: along }
  } catch (e) {
    reportError(e, `Could not share ${filename}`)
  }
}

/** Moves `fileToShare` into a new project with copies of `names`, and goes there. */
async function moveToShare(name: string, names: string[]) {
  const here = project.value
  if (fileToShare.value === null || here === null) return
  const { filename } = fileToShare.value
  isMovingToShare.value = true
  const id = await inTurn(async () => {
    const wasOpen = filename === currentFile.value
    try {
      // What goes there is what is saved, also of a file that is copied along. If that
      // does not work, nothing moves, and the edits stay in the editor.
      stopRuns()
      await fileSession?.finishOpenFile()
      if (wasOpen) {
        // It was given another name just now. Whether to go on is for the student to decide.
        if (filename !== currentFile.value) return
        // Or it would say here that the file was moved in another tab.
        closeOpenFile()
      }
      const from = { project: here.id, folder: folderOf(filename) }
      return await projects.create(name, { ...from, names, move: filename })
    } catch (e) {
      await refreshFileDrawer()
      const isHere = files.value.some((file) => file.name === filename)
      if (isHere && !isUnreachable(e)) {
        reportError(e, `Could not share ${filename}`)
        if (wasOpen && currentFile.value === null) await switchToFile(filename)
        return
      }
      // It can have moved although the answer was lost.
      void modalAlert({
        title: `Could not go to ${name}`,
        message: isHere
          ? `The server does not answer. Once it does, ${filename} is either still here, ` +
            `or in the project ${name}, which you then find under Projects.`
          : `${filename} is in the project ${name} now, which you find under Projects.`,
      })
    }
  })
  isMovingToShare.value = false
  fileToShare.value = null
  if (id !== undefined) await leaveTo(addressToShare(id, baseName(filename)))
}

/** Opens the file that the link to this page has, if it has one. */
async function openOnArrival() {
  const filename = takeFileToOpen()
  if (filename === null) return
  if (files.value.some(({ name }) => name === filename)) await switchToFile(filename)
}

/** Goes on where `moveToShare` has left the page before, if it has. */
async function shareOnArrival() {
  const filename = takeFileToShare()
  if (filename === null || project.value?.isScratch || !canShare.value) return
  if (files.value.some(({ name }) => name === filename)) await switchToFile(filename)
  await handleShare()
}

/** Asks to sign in, which one needs to share `name`, something in the project `entry`. */
async function signInToShare(entry: ProjectId, name: string) {
  const isWanted = await modalConfirm({
    title: `Share ${name}`,
    message:
      `To share ${name}, you need an account. Sign in, and Scamper offers to copy what is ` +
      `in this browser into it. Then open ${name} there to share it.`,
    confirmLabel: 'Sign In…',
  })
  if (!isWanted) return
  await offerAgain(entry)
  openSignIn()
}

// ---------- config persistence ----------

/** @returns the config with what other tabs have changed */
function latestConfig(): Config {
  return { ...config, ...readStoredConfig() }
}

/** Makes `changes` to the config, and to nothing that another tab has changed. */
function changeConfig(changes: Partial<Config>) {
  config = { ...latestConfig(), ...changes }
  writeStoredConfig(config)
}

/**
 * Reads the config an older build kept in the file system, removing it so this
 * happens once. Without it, every existing user would look brand new.
 * @returns the stored config, or null if there wasn't one
 */
async function takeLegacyConfig(): Promise<Partial<Config> | null> {
  if (!fs) return null
  try {
    if (!(await fs.fileExists(LEGACY_CONFIG_FILENAME))) return null
    const raw = await fs.loadFile(LEGACY_CONFIG_FILENAME)
    await fs.deleteFile(LEGACY_CONFIG_FILENAME)
    return JSON.parse(raw) as Partial<Config>
  } catch {
    // A leftover we can't read is one we can do without.
    return null
  }
}

async function loadConfig() {
  const stored = readStoredConfig() ?? (await takeLegacyConfig())
  config =
    stored === null
      ? firstConfig()
      : // Merge over the defaults so a config written by an older build
        // (missing a newer field) still loads with sane values.
        { ...DEFAULT_CONFIG, ...stored }
  writeStoredConfig(config)
  const { id, isScratch, role = 'owner' } =
    backend?.project ?? { id: BROWSER_SCRATCH, isScratch: true }
  // An instructor who has looked at a student's comes back to one of their own.
  if (role !== 'instructor') changeConfig(withLastProject(config, id))
  loadProjectPrefs({ id, isScratch })
}

// Records the current version as seen so its patch notes aren't shown again.
// Only ever moves forward, so running an older build never rewinds the seen
// version (which would re-show notes on a later re-upgrade).
function markVersionSeen() {
  if (compareVersions(config.lastVersionAccessed, APP_VERSION) < 0) {
    changeConfig({ lastVersionAccessed: APP_VERSION })
  }
}

// Shows patch notes for any versions the user hasn't seen yet. The version is
// recorded as seen as soon as the notes are shown (not on dismissal), so a user
// who closes the tab without clicking through still isn't shown them again.
function showPatchNotesIfNeeded() {
  const unseen = patchNotesSince(config.lastVersionAccessed, APP_VERSION)
  markVersionSeen()
  if (unseen.length > 0) {
    patchNotesToShow.value = unseen
    showPatchNotes.value = true
  }
}

/**
 * Signs out, then restarts onto local storage.
 *
 * Matters most on a shared machine: without this a student cannot hand the
 * browser to the next person without leaving their files reachable. The save
 * first is deliberate -- signing out is not a reason to lose the last edit.
 */
async function handleSignOut() {
  if (fileServer === null) return
  if (!(await finishOpenFile('Sign out'))) return
  if (!(await maySignOut(unsavedEdits))) return
  // Edits given up on must not make the browser ask as well when this restarts.
  closeOpenFile()
  if (await signOut(fileServer.client)) announceAccountChange()
  restart()
}

function openSignIn() {
  signInError.value = null
  sessionLapsed.value = false
  showSignInDialog()
}

/**
 * Shows the sign-in dialog. Someone else can have written the program on this page, and it
 * could take a password that is typed (#1005). So it is stopped first, and all panels leave
 * the page until the dialog is closed, with whatever the program shows there. The REPL goes
 * on without anything on the page, and hears of no keys (`isForPrograms`).
 */
function showSignInDialog() {
  stopRuns()
  session.stopEverything()
  showSignIn.value = true
}

/**
 * Closes the sign-in dialog. After a lapsed session that means restarting: this
 * tab holds a file system that answers 401 to everything, and starting over
 * lands on local storage, which at least works.
 */
function closeSignIn() {
  showSignIn.value = false
  if (sessionLapsed.value) restartForAccount(false)
  else void live.runNow()
}

// Set when the page reloads because of who is signed in, and need not ask about
// edits that are not saved, if they are kept (#363). Nor about files that are only in this
// page, once they are in the account (#915).
let isRestarting = false

/** @param keepsProject whether whoever is signed in then may well have this project */
function restartForAccount(keepsProject = fileServer?.user != null) {
  isRestarting = unsavedEdits?.isKeeping ?? false
  restart(keepsProject)
}

async function handleSignInPassword(email: string, password: string) {
  if (fileServer === null) return
  signInBusy.value = true
  signInError.value = await signInWithPassword(
    fileServer.client,
    email,
    password,
  )
  if (signInError.value === null && isInMemory.value) {
    await moveToAccount(fileServer.client)
    signInBusy.value = false
    return
  }
  signInBusy.value = false
  // The backend is chosen at startup, so start over rather than swapping the
  // file system out from under an open file. See server-session.ts.
  if (signInError.value !== null) return
  announceAccountChange()
  restartForAccount()
}

// What was copied into an account before the page stayed after all, for the next try (#915).
const copiedBefore: CopiedBefore = new Map()

/**
 * Goes to the account that has just been signed in to, once the files that are only in this
 * page are there (#915). The page stays if not all of them are, and the student wants that,
 * or if they have closed the dialog, since they go on working here then.
 */
async function moveToAccount(client: AuthClient) {
  const scratch = showSignIn.value ? await copyToAccount() : null
  if (scratch === null) {
    // As the file drawer says. Signing in again tries once more.
    await signOut(client)
    return
  }
  // Nothing typed from here on would get there.
  await saveCurrentFile()
  closeOpenFile()
  isRestarting = true
  announceAccountChange()
  goToProject(scratch)
}

/** @returns the id of the project that has the files now, or null if the page has to stay */
async function copyToAccount(): Promise<string | null> {
  if (!fs) return null
  stopRuns()
  isCopying.value = files.value.length > 0
  // Which reads the open file from the editor.
  const taken = await takeFilesAlong(fs, copiedBefore)
  isCopying.value = false
  if (!showSignIn.value) return null
  showSignIn.value = false
  return sayWhatWasTaken(taken)
}

/** Leaves this page for `address`, once the open file is saved. */
async function leaveTo(address: string) {
  // Not before a folder that is moved file by file is complete.
  await inTurn(async () => {
    if (!(await finishOpenFile('Leave'))) return
    // As for signing out.
    closeOpenFile()
    leaveFor(address)
  })
}

/**
 * Offers to copy what is in this browser into the account, once for each project.
 *
 * Signing in swaps the file system, so anything saved here before there was an
 * account stops being listed -- which reads as loss even though nothing was
 * lost. Asked once and remembered either way: a student who says no should not
 * be asked again every time they open Scamper. Only a copy that did not get to
 * the end is offered again (#889).
 */
async function offerLocalFiles() {
  const user = fileServer?.user ?? null
  if (user === null) return
  let isCopied = true
  try {
    const showsScratch = backend?.project?.isScratch ?? true
    isCopied = await offerLocalProjects(projects, user.id, { showsScratch })
  } catch (e) {
    reportError(e, "Could not copy your browser's files")
  }
  // Which has what was copied, even if that is not everything.
  if (isCopied) await refreshFileDrawer()
}

/**
 * Shows this release's notes on request (Help > What's New), rather than only
 * once on first opening a new version. Falls back to the newest release that
 * has any, so the menu item is never a dead end on a version that shipped
 * without notes.
 */
async function handleWhatsNew() {
  const forThisVersion = patchNotesFor(APP_VERSION)
  const notes =
    forThisVersion.length > 0
      ? forThisVersion
      : patchNotes
          // The accumulating entry describes a release nobody has cut, so it
          // is not a fallback -- it is not news yet.
          .filter((n) => n.version !== NEXT_RELEASE)
          .sort((a, b) => compareVersions(b.version, a.version))
          .slice(0, 1)
  if (notes.length === 0) {
    await modalAlert({
      title: "What's New",
      message: 'This version of Scamper has no release notes.',
    })
    return
  }
  patchNotesToShow.value = notes
  showPatchNotes.value = true
}

/** Help > About Scamper: what this is and which version is running. */
async function handleAbout() {
  await modalAlert({
    title: 'About Scamper',
    message:
      `Scamper ${APP_VERSION}\n\n` +
      'A mini-Scheme for teaching multimedia programming on the web, ' +
      'maintained by the Systems, Languages, and Automated Generation lab ' +
      'at Grinnell College.\n\n' +
      'github.com/slag-plt/scamper',
  })
}

function handlePatchNotesClose() {
  showPatchNotes.value = false
  patchNotesToShow.value = []
}

// ---------- dirty tracking ----------

// Set while a program changes the open file, as by `string->file`.
let isProgramWriting = false

/** Replaces the open file's text for a program. The student can undo that. */
function writeToOpenFile(contents: string) {
  isProgramWriting = true
  try {
    editor().replaceDoc(contents)
  } finally {
    isProgramWriting = false
  }
}

/**
 * Notes that the open file's text has changed.
 * @param isFromElsewhere whether that was on another page that has it open. Somebody
 *        else's typing makes no program run here.
 */
function makeDirty(isFromElsewhere = false) {
  isDirty.value = true
  problemsPane.noteEdit()
  showFileStatus()
  // A program that changes the file it is in would otherwise run on and on.
  if (!isProgramWriting && !isFromElsewhere) {
    live.noteEdit()
    hasMissedEdit = isCollectingTrace.value
  }
  // The REPL is not re-seeded by an edit -- it is scratch work, not a view of
  // the file -- so all it can do is say that what it started from has moved on.
  repl.noteEdit()
  // Nor is the syntax tree, which would be rebuilt under someone navigating it.
  syntaxTree.noteEdit()
  values.noteEdit()
}

function handleCursorChange(status: CursorStatus) {
  cursorStatus.value = status
}

// ---------- file operations ----------

function isEditorLoaded(): boolean {
  try {
    return editor().isLoaded()
  } catch {
    return false
  }
}

async function saveCurrentFile() {
  await fileSession?.getOpenFile()?.settled()
}

/**
 * Brings the open file up to date with a version saved somewhere else, such as
 * on another computer, unless there are edits here that are not saved (#884).
 */
async function takeNewerVersion() {
  if (isLoadingFile) return
  const file = fileSession?.getOpenFile()
  if (file === null || file === undefined) return
  // It can be edited now, or was renamed somewhere else and could not be opened again then.
  const isEditable = file.access === 'cut-off' && !isCutOff.value
  if (isEditable || !isEditedAlike(file.name, nameInEditor)) {
    await openAgain(file.name)
    return
  }
  try {
    await file.refresh()
  } catch (e) {
    // Nobody asked for this, so a file that is gone or cannot be read is only
    // worth an error once there is something to save.
    noteServerError(e)
  }
}

function showFileStatus() {
  const file = fileSession?.getOpenFile() ?? null
  fileStatus.value = file && { access: file.access, state: file.state, others: file.others }
}

/** What the open file was called when the editor opened it. */
let nameInEditor = ''

/** @returns whether the editor treats both names alike, which it uses for colours and imports */
const isEditedAlike = (a: string, b: string) =>
  extensionOf(a) === extensionOf(b) && folderOf(a) === folderOf(b)

/** @param isAgain whether the editor has that text already, so that the cursor stays */
function showInEditor({ name, text, access, awareness }: OpenFile, isAgain: boolean) {
  nameInEditor = name
  editor().openDocument(
    text, { readOnly: access !== 'edit', filename: name, awareness, isAgain })
}

/** Shows the open file as it is now, which can have been renamed somewhere else. */
function showOpenFile() {
  const wasEdited = fileStatus.value?.access === 'edit'
  showFileStatus()
  const file = fileSession?.getOpenFile() ?? null
  const before = currentFile.value
  if (file === null || before === null) return
  // The server takes no more edits of it.
  if (wasEdited && file.access !== 'edit') showInEditor(file, true)
  const { name } = file
  if (name === before) return
  currentFile.value = name
  if (!isEditedAlike(name, nameInEditor) && !isLoadingFile) {
    void openAgain(name)
    return
  }
  changeConfig({ lastOpenedFilename: name })
  noteRecentFile(name)
  void refreshFileDrawer()
}

/** The file that the server was the last to close. */
let ended: LiveDocument | null = null

/**
 * Saves what the server did not take of {@link ended}, and opens that again, or the copy
 * that the edits are in. Lets go of the file if it is gone.
 */
const handleEnded = oneAtATime(async () => {
  const file = ended
  if (file === null) return
  await refreshProject()
  if (isProjectOver) return
  const isOpen = () => fileSession?.getOpenFile() === file
  if (isOpen()) {
    if (!(await file.settled())) {
      // This comes again with the next look at the file.
      await announceSaveProblem()
      return
    }
    saveProblem.value = null
  }
  if (file.movedTo !== null && isOpen() && !isLoadingFile) {
    await handleMoved(file.name, file.movedTo)
    return
  }
  const savedAs = (await bringBackEdits()).get(file.name)
  if (savedAs === undefined) await refreshFileDrawer()
  // Then it is about to be left anyway. If not, `takeNewerVersion` gets here again.
  if (!isOpen() || isLoadingFile) return
  if (savedAs !== undefined || files.value.some(({ name }) => name === file.name)) {
    await openAgain(savedAs ?? file.name)
    return
  }
  closeOpenFile()
  await modalAlert({
    title: `${file.name} was deleted`,
    message:
      `${file.name} was deleted somewhere else, such as on another computer, so ` +
      'Scamper closed it here too.',
  })
})

/** Lets go of the open file, which is in the project with the id `project` now. */
async function handleMoved(filename: string, project: string) {
  closeOpenFile()
  await refreshFileDrawer()
  // Those that it got just before it moved.
  await bringBackEdits()
  const isWanted = await modalConfirm({
    title: `${filename} was moved`,
    message:
      `You moved ${filename} to another project, perhaps in another tab, so Scamper closed ` +
      'it here. Do you want to go there?',
    confirmLabel: 'Open That Project',
    cancelLabel: 'Stay Here',
  })
  if (isWanted) goToProject(project)
}

/** @param place where that is if not here, as in " in the project lab 3" */
async function announceKeptBoth(filename: string, copy: string, place = '') {
  await modalAlert({
    title: 'Changed in two places',
    message:
      `${filename}${place} was changed somewhere else, such as on another computer, ` +
      'while you were changing it here.\n\nBoth versions are kept. The other ' +
      `one is still ${filename}, and yours is now ${copy}.`,
  })
}

/**
 * Saves the edits that an earlier visit could not, such as one that was offline
 * when the browser was closed (#363), or that the server did not take, and tells the
 * student. They stay in this browser until that has worked.
 * @returns which file of this project has them now, for each that they were made to
 */
async function bringBackEdits(): Promise<Map<string, string>> {
  const places = new Map<string, string>()
  if (!backend || unsavedEdits === null) return places
  // To the files as they are stored, which is what the edits were made to.
  const here = { backend, liveFiles }
  const hadSome = await unsavedEdits.forEachEarlier(async (edits) => {
    const { filename, key } = edits
    try {
      const saved = await bringBackToProject(here, projects, edits)
      unsavedEdits.drop(key)
      if (saved === null) return
      if (saved.project === undefined) places.set(filename, saved.copy ?? saved.filename)
      const place = saved.project === undefined ? '' : ` in the project ${saved.project.name}`
      if (saved.isRescued) {
        void modalAlert({
          title: 'Your changes are in Scratch',
          message:
            `You cannot change ${saved.filename} now: you do not have its project, may only ` +
            'look at it, or there is no room in it. So your last changes to it are now in ' +
            `${saved.copy ?? saved.filename}, in your own project Scratch.`,
        })
      } else if (saved.copy !== null) {
        void announceKeptBoth(saved.filename, saved.copy, place)
      } else {
        void modalAlert({
          title: 'Your changes are saved',
          message:
            `Scamper saved the changes to ${saved.filename}${place} that were still in ` +
            'this browser.',
        })
      }
    } catch (e) {
      // As Scamper starts, nobody types yet, and the files are without these edits.
      if (!isLoading.value && noteServerError(e)) return
      if (e instanceof MissingCodeError) reportError(e, `Could not save the changes to ${filename}`)
      else if (!reportServerError(e)) void offerEdits(edits, e)
    }
  })
  if (hadSome) await refreshFileDrawer()
  return places
}

/** Offers to download edits that could not be brought back, since nothing else shows them. */
async function offerEdits({ filename, contents }: Edits, why: unknown): Promise<void> {
  const reason = why instanceof Error ? why.message : String(why)
  const isWanted = await modalConfirm({
    title: `Could not save the changes to ${filename}`,
    message:
      `${reason}\n\nThey are still in this browser, and Scamper tries to save them again ` +
      'the next time that you open it here. To have them elsewhere too, download the file ' +
      'as you left it.',
    confirmLabel: 'Download',
    cancelLabel: 'Close',
  })
  if (isWanted) download(filename, new Blob([contents]))
}

/** Lets go of the open file, and of whatever kept it from being saved. */
function discardOpenFile() {
  fileSession?.discardOpenFile()
  currentFile.value = null
  saveProblem.value = null
  showFileStatus()
}

/**
 * Whether the open file is something Run can actually run (#385): a Scamper
 * program, rather than a text file or an image.
 */
const isRunnableFile = computed(
  () =>
    currentFile.value !== null && fileKindOf(currentFile.value) === 'scamper',
)

/**
 * The open file when it holds bytes rather than text, and the object URL its
 * picture is drawn from if it is an image (#385).
 *
 * Null whenever the editor holds the open file, which is the ordinary case.
 */
const binaryFile = ref<{ name: string; url: string | null } | null>(null)

/** Releases the object URL backing the shown picture, if there is one. */
function releaseBinaryFile() {
  if (binaryFile.value?.url != null) URL.revokeObjectURL(binaryFile.value.url)
  binaryFile.value = null
}

/**
 * Opens a binary file: selected in the drawer and shown, but never loaded into
 * the editor (#385).
 *
 * `initializeDummyDoc` leaves the editor reporting itself unloaded, and that is
 * already the guard everything needs, `canRun` for one. Nothing can write a
 * decoded image back over the original, since the session has no text for it.
 */
async function openBinaryFile(filename: string) {
  if (!fs || !fileSession) return
  // Saves and closes whatever was open, exactly as a switch to a text file
  // does -- but without loading this one, which has no text to load.
  await fileSession.switchToBinary(filename)
  showFileStatus()
  stopRuns()
  editor().initializeDummyDoc()
  releaseBinaryFile()
  currentFile.value = filename
  isDirty.value = false

  let url: string | null = null
  if (isImageName(filename)) {
    try {
      const bytes = await fs.loadBytes(filename)
      url = URL.createObjectURL(new Blob([bytes]))
    } catch (e) {
      reportError(e, `Could not open ${filename}`)
    }
  }
  binaryFile.value = { name: filename, url }
}

/**
 * Stops whatever runs the open file, which is about to be left. Also called before it
 * is saved for that, as a program that keeps changing it would never let it be.
 */
function stopRuns() {
  session.abandonRun()
  // One scheduled by the last keystroke, and the ones behind the example marks.
  live.cancel()
  examples.cancel()
}

/**
 * Opens `filename`, unless the open file cannot be saved or `filename` cannot be
 * loaded. Then everything stays as it is (#886).
 * @param options.find text to go to in the file, once it is open
 * @param options.startsAtEnd whether to go to the end of it, to write something there
 */
async function switchToFile(
  filename: string,
  { find, startsAtEnd = false }: { find?: string; startsAtEnd?: boolean } = {},
): Promise<void> {
  if (!fs || !fileSession) return
  const focused = document.activeElement
  isLoadingFile = true
  stopRuns()

  try {
    if (isBinaryName(filename)) {
      await openBinaryFile(filename)
    } else {
      // Forces a save of the outgoing file before loading the new one so a
      // quick edit is never lost on switch (issue #238).
      // It can have been given another name just now.
      await fileSession.switchTo(filename, (file) => {
        stopRuns()
        releaseBinaryFile()
        const isAgain = file.name === currentFile.value
        currentFile.value = file.name
        showFileStatus()
        showInEditor(file, isAgain)
      })
      void offerDownload(filename)
      if (find !== undefined || startsAtEnd) {
        const end = editor().getDoc().length
        if (find === undefined) editor().selectRange(end, end)
        else selectText(find)
        // Loading takes a while on a slow connection. Someone who has moved on
        // by then, say to the search field, would type over the selection. What had
        // the focus can also be gone, as the buttons are that are here without a file.
        const { activeElement } = document
        if (activeElement === focused || activeElement === document.body) moveToEditor()
      }
    }
  } catch (e) {
    reportError(e, `Could not open ${filename}`)
    // Whatever wanted to open a file may have just made or renamed it, and the one that
    // is still open can have changed while the other loaded.
    void refreshFileDrawer().then(takeNewerVersion)
    return
  } finally {
    isLoadingFile = false
  }
  // At once, not after the listing below: until then it would show the old
  // file's tree over the new one, and a click would select the wrong code.
  moveAstToOpenFile()
  values.close()

  session.resetOutput()
  announcer.forget()
  // The last run was of the file that has gone, as its output was.
  environment.forget()
  debugConsole.forget()
  changeConfig({ lastOpenedFilename: currentFile.value })
  if (currentFile.value !== null) noteRecentFile(currentFile.value)
  await refreshFileDrawer()
  // With live evaluation on, the file that has just been opened shows its
  // output at once rather than an empty pane waiting for a keystroke. Last of
  // all, because this checks `canRun`, which refuses while a file is loading.
  await live.runNow()
}

/**
 * Opens `filename` in place of the open file, which that has become or which can be edited
 * by now. Whoever is reading or running it can go on with that.
 */
async function openAgain(filename: string): Promise<void> {
  if (!fileSession) return
  isLoadingFile = true
  try {
    await fileSession.switchTo(filename, (file) => {
      const before = editor().getDoc()
      showInEditor(file, true)
      showOpenFile()
      if (editor().getDoc() !== before) makeDirty(true)
    })
    void offerDownload(filename)
  } catch (e) {
    // `onSaveError` has said why edits are not saved.
    const isNoted = e instanceof UnsavedEditsError || noteServerError(e)
    if (!isNoted) reportError(e, `Could not open ${filename}`)
  } finally {
    isLoadingFile = false
  }
}

/**
 * Says why nothing can be typed into the open file `filename`, and what to do instead. Not
 * if nobody would expect to, or it is only for want of a connection.
 */
async function offerDownload(filename: string): Promise<void> {
  const isEditable = fileStatus.value?.access !== 'view'
  if (isEditable || isViewOnly.value || isHiddenName(filename)) return
  if (fileSession?.getOpenFile()?.awareness) {
    // It is live, so the server could edit it.
    await modalAlert({
      title: `${filename} cannot be edited now`,
      message:
        'The account that this project belongs to is full, so Scamper can only show its ' +
        'files. Its owner can make room by deleting projects that they do not need any ' +
        'more. To make room in Scratch, delete files, and then their versions under File ' +
        'History.',
    })
    return
  }
  const isWanted = await modalConfirm({
    title: `${filename} cannot be edited here`,
    message:
      'Scamper can only show it, since it is too large or not all of it is text. ' +
      'You can download it to edit it in another program.',
    confirmLabel: 'Download',
    cancelLabel: 'Close',
  })
  if (isWanted) await handleDownload(filename)
}

/**
 * Deals with the two errors that are not about what was attempted.
 *
 * A session can end mid-edit -- it expires, or an administrator resets the
 * password -- and the answer to that is to sign in again. A server that cannot be
 * reached is the same kind of thing: wifi drops, laptops sleep, servers restart
 * during a deploy.
 *
 * @returns whether `error` is one of them
 */
function reportServerError(error: unknown): boolean {
  if (isNotSignedIn(error)) {
    sessionLapsed.value = true
    signInError.value =
      'Your session ended, so nothing more is saved to your account. Your changes ' +
      'are kept in this browser. Sign in to carry on.'
    showSignInDialog()
    return true
  }
  if (isUnreachable(error)) {
    // The request that just failed is better evidence than any heartbeat, so
    // the indicator flips now rather than up to a beat later.
    Connectivity.reportUnreachable()
    void announceOffline()
    return true
  }
  return false
}

/**
 * As `reportServerError`, for something that nobody asked for just now, such as listing the
 * files again. A server that is out of reach takes no message then, which would take the
 * keyboard from whoever is typing (#954). The file drawer says "Offline".
 */
function noteServerError(error: unknown): boolean {
  if (!isUnreachable(error)) return reportServerError(error)
  Connectivity.reportUnreachable()
  return true
}

/**
 * Reports an error in a message one can close. None is a reason to take the editor
 * away from someone in the middle of writing a program (#890).
 * @param title what could not be done, such as "Could not delete lab.scm"
 */
function reportError(error: unknown, title: string): void {
  if (reportServerError(error)) return
  if (error instanceof MissingCodeError) {
    void offerReload(
      title,
      'A part of Scamper could not be loaded, since the connection broke or there is a new ' +
        'version. Reload the page to try again.',
    )
    return
  }
  if (error instanceof UnsavedEditsError) {
    void announceSaveProblem()
    return
  }
  const message = error instanceof Error ? error.message : String(error)
  void modalAlert({ title, message })
  // Which can be the reason.
  void refreshProject()
}

/** Offers to load the page again, for the reason that `message` gives. */
async function offerReload(title: string, message: string): Promise<void> {
  const isWanted =
    await modalConfirm({ title, message, confirmLabel: 'Reload', cancelLabel: 'Not Now' })
  if (isWanted) restartForAccount(true)
}

// Set while the message below is on screen, so that whatever finds the file not
// saved can say so, without saying it twice.
let saveProblemAnnounced = false

/** Says why the open file cannot be saved. */
async function announceSaveProblem(): Promise<void> {
  if (saveProblemAnnounced || isProjectOver) return
  // Then the server has closed it, and this browser has no room for its edits.
  const isOnlyHere = isCurrentFileReadOnly.value
  if (saveProblem.value === null && !isOnlyHere) {
    // Those two have a message of their own.
    if (sessionLapsed.value) return
    if (connection.value === 'offline') return announceOffline()
  }
  const { filename, reason } = saveProblem.value ?? {
    filename: currentFile.value ?? 'The open file',
    reason: isCutOff.value ? `${CUT_OFF}.` : 'The server does not answer.',
  }
  const title = `Could not save ${filename}`
  saveProblemAnnounced = true
  if (isCutOff.value && !isOnlyHere && unsavedEdits?.isKeeping) {
    // Which saves them as a text, and takes no live connection.
    await offerReload(
      title, `${reason}\n\nYour changes are kept in this browser. Reload the page to save them.`)
  } else {
    await modalAlert({
      title,
      message: isOnlyHere
        ? 'The server does not take your last changes, and this browser has no room to keep ' +
          'them. Please copy them from the editor, and then reload the page.'
        : `${reason}\n\nYour changes are still in the editor. ` +
          'Scamper keeps trying to save them, but until that works, keep this tab open.',
    })
  }
  saveProblemAnnounced = false
}

// Set once the offline notice was shown, so that a burst of failures produces one
// dismissable modal rather than a queue of identical ones.
let offlineAnnounced = false

/**
 * Says the server has gone away, once per outage, in a modal that closes.
 *
 * Only the open file can be edited then, and its edits are kept in the browser
 * (#363). Mirroring a user's files client-side so file operations keep working is
 * issue #364.
 */
async function announceOffline(): Promise<void> {
  if (offlineAnnounced) return
  offlineAnnounced = true
  await modalAlert({
    title: 'Scamper is offline',
    message:
      'Scamper cannot reach the server, so your files are out of reach for ' +
      'the moment.\n\nYou can keep writing and running code. Your changes are ' +
      'kept in this browser, and Scamper saves them to your account once the ' +
      'connection comes back. If you close it before then, it saves them the ' +
      'next time you open it in this browser.',
  })
}

/**
 * Refuses an action that needs the file server while it is out of reach.
 *
 * Dismissable, and it stops the action rather than letting it half-happen:
 * offline there is nowhere to write, so a delete that "succeeded" locally would
 * be a lie the next listing corrects.
 *
 * @param action what was being attempted, e.g. "Renaming a file"
 * @returns true iff the action may go ahead
 */
async function requireServer(action: string): Promise<boolean> {
  if (!filesOnServer || connection.value === 'online') return true
  await modalAlert({
    title: 'Scamper is offline',
    message:
      `${action} needs the Scamper server, which cannot be reached right ` +
      'now. Check your connection and try again — your open file is still ' +
      'here in the editor.',
  })
  return false
}

/** Covers the IDE with `error`, for when there is nothing to work with. */
function displayError(error: string) {
  loadingContent.value = error
  isLoading.value = true
}

// ---------- header event handlers ----------

function toggleSidebar() {
  isSidebarVisible.value = !isSidebarVisible.value
}

// ---------- sidebar event handlers ----------

/**
 * @returns what there is that is called `filename`, including a file just made on
 *          another computer, or null if there is nothing
 *
 * `FS.fileExists` alone can miss that one (#887). It has to be quick for programs
 * that call it in a loop, so for the server it goes by the last listing.
 */
async function whatIsCalled(filename: string): Promise<'File' | 'Folder' | null> {
  if (!fs) throw new Error('FileSystem not initialized')
  const allFiles = await populateFileDrawer()
  if (await fs.fileExists(filename)) return 'File'
  return isFolder(filename, allFiles) ? 'Folder' : null
}

/** Says so if something is called `filename` already. @returns whether it is */
async function refuseTakenName(filename: string): Promise<boolean> {
  const taken = await whatIsCalled(filename)
  if (taken !== null) {
    await modalAlert({ message: `${taken} ${filename} already exists!` })
  }
  return taken !== null
}

/** Says so if a `kind` cannot be called `name`. @returns whether that is so */
async function refuseBadName(
  name: string,
  kind: DrawerItem['kind'] = 'file',
): Promise<boolean> {
  const problem = problemWithName(name, kind)
  if (problem !== null) await modalAlert({ message: problem })
  return problem !== null
}

/** @param folder the folder to make it in */
async function handleCreate(folder = '') {
  if (!(await requireServer('Creating a file'))) return
  const typed = await modalPrompt({
    title: 'New file',
    message:
      `Enter a file name for your new program${folder && ` in ${folder}`}. ` +
      'Without a suffix, it gets .scm.',
    defaultValue: '.scm',
    selected: '',
  })
  if (typed === null) return
  // Typing the suffix in front of the one filled in leaves two of them.
  const name = typed.trim().replace(/\.scm\.scm$/, '.scm')
  if (name === '' || name === '.scm') {
    await modalAlert({ message: 'Your new file needs a name before the .scm.' })
    return
  }
  if (await refuseBadName(name)) return
  const filename = nameIn(folder, withSuffix(name, '.scm'))
  if (isBinaryName(filename)) {
    // There is nothing sensible to put in an empty PNG, and the editor could
    // not open it afterwards. Uploading one is the way to get one (#385).
    await modalAlert({
      message: `Scamper cannot create ${filename}: files of that kind have to be uploaded.`,
    })
    return
  }
  // A Scheme comment only makes sense in a Scheme file; anything else starts
  // empty rather than with a stray semicolon (#385). The lines after it are for the
  // program, which would otherwise start within the comment.
  await makeFile(
    filename, fileKindOf(filename) === 'scamper' ? `; ${baseName(filename)}\n\n` : '')
}

/** Saves `contents` as a new file and opens it, at its end. */
async function makeFile(filename: string, contents: string) {
  try {
    if (await refuseTakenName(filename)) return
    await fs?.saveFile(filename, contents)
  } catch (e) {
    // Often just a name that the file system does not take, such as a very long
    // one.
    reportError(e, `Could not create ${filename}`)
    return
  }
  await switchToFile(filename, { startsAtEnd: true })
}

/** Opens a small program to change, which is a file like any other. */
async function handleOpenExample() {
  const filename = 'example.scm'
  if (files.value.some(({ name }) => name === filename)) {
    // From an earlier time, maybe with changes.
    await switchToFile(filename, { startsAtEnd: true })
    return
  }
  if (await requireServer('Creating a file')) await makeFile(filename, example)
}

/** @param parent the folder to make it in */
async function handleCreateFolder(parent = '') {
  if (!fs) return
  if (!(await requireServer('Creating a folder'))) return
  const typed = await modalPrompt({
    title: 'New folder',
    message: `Enter a name for the new folder${parent && ` in ${parent}`}`,
  })
  const base = typed?.trim() ?? ''
  if (base === '' || (await refuseBadName(base, 'folder'))) return
  const folder = nameIn(parent, base)
  try {
    if (await refuseTakenName(folder)) return
    await fs.saveFile(nameIn(folder, FOLDER_FILE), '')
  } catch (e) {
    reportError(e, `Could not create ${folder}`)
    return
  }
  setFoldersOpen(parent === '' ? [folder] : [parent, folder], true)
  await refreshFileDrawer()
}

/**
 * Writes an uploaded file to storage, as bytes or as text according to its name.
 *
 * Both upload paths -- the picker and the drop target -- go through here, so
 * neither can be the one that still decodes an image as UTF-8. That is what
 * upload did before #385, which quietly destroyed every binary file it took.
 */
async function writeUpload(target: FS.t, filename: string, file: File) {
  if (isBinaryName(filename)) {
    await target.saveBytes(filename, new Uint8Array(await file.arrayBuffer()))
  } else {
    await target.saveFile(filename, await file.text())
  }
}

let lastChange: Promise<unknown> = Promise.resolve()

/**
 * Does `change` once the ones before it are done. What moves or uploads a file first
 * checks that no other has its new name, so two at once could both take the same one,
 * and the second would replace the first.
 */
function inTurn<T>(change: () => Promise<T>): Promise<T> {
  const result = lastChange.then(change)
  lastChange = result.catch(() => undefined)
  return result
}

/** Uploads `file` to `folder` and opens it, asking first if that replaces another one. */
async function uploadFile(file: File, folder: string) {
  if (!fs || !fileSession) return
  const filename = nameIn(folder, file.name)
  try {
    const taken = await whatIsCalled(filename)
    if (taken === 'Folder') {
      await modalAlert({ message: `Folder ${filename} already exists!` })
      return
    }
    if (taken === 'File') {
      const ok = await modalConfirm({
        title: 'Overwrite file',
        message: `File "${filename}" already exists. Do you want to overwrite it?`,
        confirmLabel: 'Overwrite',
      })
      if (!ok) return
    }
    await fileSession.replaceFile(filename, (storage) => writeUpload(storage, filename, file))
  } catch (e) {
    // Often just a photo that is too large.
    reportError(e, `Could not upload ${filename}`)
    return
  }
  // The editor has the text that was just replaced.
  if (filename === currentFile.value) {
    discardOpenFile()
    editor().initializeDummyDoc()
  }
  await switchToFile(filename)
}

/**
 * Asks for a file and uploads it. The picker is made here rather than kept in
 * the markup because two places offer an upload -- the drawer and the File
 * menu -- and one transient input is simpler than a hidden one per caller.
 * @param folder the folder to upload it to
 */
function handlePickUpload(folder = '') {
  const input = document.createElement('input')
  input.type = 'file'
  input.addEventListener('change', () => {
    const file = input.files?.[0]
    if (file) void handleUploadFile(file, folder)
  })
  input.click()
}

async function handleUploadFile(file: File, folder: string) {
  if (!(await requireServer('Uploading a file'))) return
  await inTurn(() => uploadFile(file, folder))
}

async function handleFileDrop(droppedFiles: readonly File[], folder: string) {
  if (!(await requireServer('Uploading files'))) return
  for (const file of droppedFiles) await inTurn(() => uploadFile(file, folder))
}

/**
 * Saves the open file now, or says why that does not work.
 *
 * Scamper saves on its own, so this exists because File > Save is where a
 * student will look when they want to be sure.
 */
async function handleSave() {
  if (!fileSession || currentFile.value === null) return
  if (!(await requireServer('Saving a file'))) return
  if (fileStatus.value?.access === 'cut-off' && cutOffNotice.value !== undefined) {
    // Which the file drawer says as well, but that can be closed.
    await modalAlert({
      title: `${currentFile.value} cannot be edited here`, message: cutOffNotice.value })
    return
  }
  const isSaved = (await fileSession.getOpenFile()?.pin()) ?? true
  // Or all is well, but more was typed than could be saved so far.
  if (isSaved || saveState.value === 'saving') return
  // Said again, as that can have been a while ago.
  await announceSaveProblem()
}

/**
 * Asks for another name for `source`, or for its copy. Typing replaces only what is
 * before the suffix, and a name without one keeps that of `source`.
 * @returns the name without its folder, or null if there is none or it is the same
 */
async function askForName(
  source: string,
  { title, message, suggested }: { title: string; message: string; suggested: string },
): Promise<string | null> {
  const [stem] = splitName(suggested)
  const typed = await modalPrompt({ title, message, defaultValue: suggested, selected: stem })
  const old = baseName(source)
  // The database takes a name with a space after it for the one without.
  const name = withSuffix(typed?.trim() ?? '', splitName(old)[1])
  if (name === '' || name === old || (await refuseBadName(name))) return null
  return name
}

/**
 * Asks before a rename destroys the recoverable history of a deleted file that
 * used to hold `name`.
 * @returns true if the rename should go ahead
 */
async function confirmDiscardingHistory(name: string): Promise<boolean> {
  if (!fileHistory) return true
  const existing = await fileHistory.index(name)
  if (existing.deletedAt === undefined || existing.snapshots.length === 0) {
    return true
  }
  return modalConfirm({
    title: 'Discard saved history',
    message:
      `A deleted file named "${name}" still has ${existing.snapshots.length.toString()} ` +
      'saved versions you could recover. Using that name discards them.',
    confirmLabel: 'Discard them',
    danger: true,
  })
}

/**
 * Gives files other names, one after the other. The history of each comes along,
 * and the open file stays open.
 * @param moves the old name of each file and its new one, which has to be free
 * @returns how many were done, and why it stopped if that is not all of them
 */
async function moveFiles(
  moves: readonly (readonly [from: string, to: string])[],
): Promise<{ done: number; error?: unknown }> {
  if (!fileSession) return { done: 0 }
  const result: { done: number; error?: unknown } = { done: 0 }
  isChangingFolder.value = moves.length > 1
  if (moves.some(([from]) => from === currentFile.value)) stopRuns()
  try {
    for (const [from, to] of moves) {
      // N.B., renaming closes the fs worker's handle to the file, so an open
      // one is loaded fresh afterwards. The session saves it and serializes
      // against any in-flight save first.
      await fileSession.renameFile(from, to)
      result.done++
    }
  } catch (error) {
    result.error = error
  }
  const open = fileSession.getCurrentFile()
  const isMoved = open !== null && moves.some(([, to]) => to === open)
  if (isMoved) currentFile.value = open
  await refreshFileDrawer()
  isChangingFolder.value = false
  // Not when the student has picked another file meanwhile, which is loading.
  if (isMoved && !isLoadingFile) await switchToFile(open)
  return result
}

/**
 * Gives a file another name, after checking that it is free.
 * @returns the new name, if it has it now
 */
async function moveFile(
  from: string,
  to: string,
  problem: string,
): Promise<string | undefined> {
  try {
    // A deleted file's history is kept under its old name so it can be
    // recovered (#42), and renaming onto that name overwrites it. Ask first,
    // the way an upload asks before overwriting a file -- silently discarding
    // the one thing that made a deleted file recoverable is the worst
    // outcome here.
    if (!(await confirmDiscardingHistory(to))) return
    // Last, since that question can stay open for a while.
    if (await refuseTakenName(to)) return
  } catch (e) {
    reportError(e, problem)
    return
  }
  const { error } = await moveFiles([[from, to]])
  if (error === undefined) return to
  reportError(error, problem)
}

async function handleRename(from: string): Promise<string | undefined> {
  if (!(await requireServer('Renaming a file'))) return
  const newBase = await askForName(from, {
    title: 'Rename file',
    message: `Enter a new filename for ${from}`,
    suggested: baseName(from),
  })
  if (newBase === null) return
  const to = nameIn(folderOf(from), newBase)
  return inTurn(() => moveFile(from, to, `Could not rename ${from}`))
}

/** Asks for a folder to move `item` to, and does that. */
async function handleMove(item: DrawerItem): Promise<string | undefined> {
  if (!(await requireServer(`Moving a ${item.kind}`))) return
  const places = placesFor(item, folders.value)
  if (places.length === 0) return
  const folder = await modalChoice({
    title: `Move ${item.kind}`,
    message: `Choose a folder for ${baseName(item.name)}`,
    choices: places.map((name) => ({ value: name, label: name || '(No folder)' })),
    confirmLabel: 'Move',
  })
  if (folder === null) return
  const to = nameIn(folder, baseName(item.name))
  const problem = `Could not move ${item.name}`
  const moveItem = item.kind === 'file' ? moveFile : moveFolder
  return inTurn(() => moveItem(item.name, to, problem))
}

/** Moves a file that was dropped on `folder`, which is '' for the drawer itself. */
async function handleMoveDrop(from: string, folder: string): Promise<string | undefined> {
  if (!(await requireServer('Moving a file'))) return
  return inTurn(async () => {
    // An earlier drop may have moved the file, or there is no such folder any more.
    const isShown = files.value.some((file) => file.name === from) &&
      ['', ...folders.value].includes(folder)
    // As in handleSelectFile.
    if (!isShown || isLoadingFile) return
    return moveFile(from, nameIn(folder, baseName(from)), `Could not move ${from}`)
  })
}

async function handleRenameFolder(from: string): Promise<string | undefined> {
  if (!(await requireServer('Renaming a folder'))) return
  const typed = await modalPrompt({
    title: 'Rename folder',
    message: `Enter a new name for the folder ${from}`,
    defaultValue: baseName(from),
  })
  const newBase = typed?.trim() ?? ''
  if (newBase === '' || newBase === baseName(from)) return
  if (await refuseBadName(newBase, 'folder')) return
  const to = nameIn(folderOf(from), newBase)
  return inTurn(() => moveFolder(from, to, `Could not rename ${from}`))
}

/**
 * {@link confirmDiscardingHistory} for the files of a folder: asks once, however
 * many of the names in `to` belong to deleted files.
 */
async function confirmDiscardingHistories(to: ReadonlySet<string>): Promise<boolean> {
  const histories = await fileHistory?.list() ?? []
  const deleted = histories.filter((h) => h.deletedAt !== undefined && to.has(h.filename))
  if (deleted.length === 0) return true
  return modalConfirm({
    title: 'Discard saved history',
    message:
      'Deleted files with these names still have saved versions you could ' +
      'recover. Using the names discards them.\n\n' +
      deleted.map((h) => h.filename).join('\n'),
    confirmLabel: 'Discard them',
    danger: true,
  })
}

/** Says so if nothing is in `folder` any more, or only the history of deleted files. */
async function refuseNoFiles(folder: string, inside: readonly FileEntry[]): Promise<boolean> {
  if (inside.length > 0) return false
  await modalAlert({ message: `There are no files in ${folder}.` })
  return true
}

/**
 * Gives a folder another name, which is to give one to each of its files. If there
 * is a folder of that name already, they are put together, which is also how a move
 * that was interrupted is finished.
 * @returns the new name, if all of it has that now
 */
async function moveFolder(
  from: string,
  to: string,
  problem: string,
): Promise<string | undefined> {
  if (!fileSession) return
  let moves: [from: string, to: string][]
  try {
    const movesNow = (allFiles: readonly FileEntry[]) =>
      filesInside(from, allFiles).map(({ name }): [string, string] => [
        name,
        movedWith(name, from, to),
      ])

    const before = await populateFileDrawer()
    if (await refuseNoFiles(from, filesInside(from, before))) return
    if (isFolder(to, before)) {
      const ok = await modalConfirm({
        title: 'Put folders together',
        message:
          `There is a folder ${to} already. Do you want to move the files of ${from} into it?`,
        confirmLabel: 'Move',
      })
      if (!ok) return
    }
    const newNames = movesNow(before).map(([, name]) => name)
    if (!(await confirmDiscardingHistories(new Set(newNames)))) return

    // If the open file cannot be saved, then nothing has moved yet. If it is saved
    // as a copy, then that has to be in the list below.
    const open = currentFile.value
    if (open !== null && isInside(open, from)) {
      stopRuns()
      await fileSession.finishOpenFile()
    }

    // Last, since those questions can stay open for a while. The files that move
    // count too: labs/labs/a.scm goes to labs/a.scm, but labs/labs/labs/a.scm
    // would go to labs/labs/a.scm, and replace it if it is still there.
    const allFiles = await populateFileDrawer()
    moves = movesNow(allFiles)
    const names = new Set(filesInside('', allFiles).map((f) => f.name))
    for (const [, name] of moves) refuseNameClash(name, names)
    const taken = moves.map(([, name]) => name)
      .filter((name) => names.has(name) && !isFolderFile(name))
    if (taken.length > 0) {
      await modalAlert({
        title: problem,
        message: `There are files with these names already:\n\n${taken.join('\n')}`,
      })
      return
    }
  } catch (e) {
    reportError(e, problem)
    return
  }

  const wereOpen = [...openFolders.value].filter((f) => f === from || isInside(f, from))
  setFoldersOpen(wereOpen.map((f) => (f === from ? to : movedWith(f, from, to))), true)
  const { done, error } = await moveFiles(moves)
  if (error === undefined) {
    setFoldersOpen(wereOpen, false)
    return to
  }
  reportError(error, problem)
  if (done > 0) {
    await modalAlert({
      title: problem,
      message:
        `Some of the files are in ${to} now, and the others are still in ${from}. ` +
        'Nothing is lost. To move the others as well, do the same again.',
    })
  }
}

async function handleDeleteFolder(folder: string) {
  if (!fileSession) return
  if (!(await requireServer('Deleting a folder'))) return
  const problem = `Could not delete ${folder}`
  let done = 0
  try {
    const files = filesInside(folder, await populateFileDrawer())
    if (await refuseNoFiles(folder, files)) return
    const inside = files.map((file) => file.name)
    const count = inside.filter((name) => !isFolderFile(name)).length
    const what = count === 0 ? '' : ` and the ${count === 1 ? 'file' : `${count.toString()} files`} in it`
    const ok = await modalConfirm({
      title: 'Delete folder',
      message: `Are you sure you want to delete the folder ${folder}${what}?`,
      confirmLabel: 'Delete',
      danger: true,
    })
    if (!ok) return
    isChangingFolder.value = true
    for (const name of inside) {
      await fileSession.deleteFile(name)
      done++
      // As in handleDelete.
      if (name === currentFile.value) closeOpenFile()
    }
    setFoldersOpen([folder], false)
  } catch (e) {
    reportError(e, problem)
    if (done > 0) {
      await modalAlert({
        title: problem,
        message:
          'Some of the files in it are deleted. To delete the others as well, do the same again.',
      })
    }
  }
  await refreshFileDrawer()
  isChangingFolder.value = false
}

/** @returns whether File History will have a version of `filename` once it is deleted */
async function isRetrievable(filename: string): Promise<boolean> {
  // An open text gets one as it is deleted.
  if (fileSession?.getOpenFile()?.name === filename) return true
  try {
    return ((await fileHistory?.index(filename))?.snapshots.length ?? 0) > 0
  } catch {
    return false
  }
}

async function handleDelete(target: string) {
  if (!fileSession) return
  if (!(await requireServer('Deleting a file'))) return
  const hint = (await isRetrievable(target)) ? ' (You can retrieve it from File History.)' : ''
  const ok = await modalConfirm({
    title: 'Delete file',
    message: `Are you sure you want to delete ${target}?${hint}`,
    confirmLabel: 'Delete',
    danger: true,
  })
  if (!ok) return
  try {
    // The session awaits any in-flight save before removing the file, so an open
    // OPFS writable can't block the delete (issue #184).
    await fileSession.deleteFile(target)
  } catch (e) {
    reportError(e, `Could not delete ${target}`)
    // It may be gone already.
    await refreshFileDrawer()
    return
  }
  // Deleting some other file leaves the editor alone: what is open is still
  // open, and stopping its run would be a surprise. Asked only now, since the
  // student can have opened another one meanwhile.
  if (target === currentFile.value) closeOpenFile()
  await refreshFileDrawer()
}

/**
 * Returns the IDE to its no-file state: nothing open, an empty editor, and no
 * run left over from the file that was. Shared by delete and File > Close File,
 * which differ only in whether the file itself survives.
 */
function closeOpenFile() {
  discardOpenFile()
  releaseBinaryFile()
  editor().initializeDummyDoc()
  changeConfig({ lastOpenedFilename: null })
  stopRuns()
  session.resetOutput()
  announcer.forget()
  // Its ranges were into the file that has gone.
  syntaxTree.close()
  values.close()
  environment.forget()
  debugConsole.forget()
  isDirty.value = false
}

/**
 * Saves the open file before it is let go of, and asks if that is not possible.
 * @param action what is about to happen, as in "Close and lose them?"
 * @returns whether to go ahead
 */
async function finishOpenFile(action: string): Promise<boolean> {
  if (!fileSession || currentFile.value === null) return true
  stopRuns()
  try {
    await fileSession.finishOpenFile()
    return true
  } catch (e) {
    if (!(e instanceof UnsavedEditsError)) throw e
    const reason = connection.value === 'offline' ? ', since the server cannot be reached' : ''
    return modalConfirm({
      title: `${action} without saving?`,
      message:
        `${currentFile.value} has changes that could not be saved${reason}. ` +
        `${action} and lose them?`,
      confirmLabel: `${action} and lose changes`,
      danger: true,
    })
  }
}

/** Closes the open file, saving it first so nothing typed is lost. */
async function handleCloseFile() {
  if (await finishOpenFile('Close')) closeOpenFile()
}

/**
 * Copies `source` to a name the user picks.
 * @param options.open whether to switch to the copy (File > Save As) or leave
 *        the current file open (the drawer's Duplicate).
 * @param options.title what the prompt calls itself.
 */
async function copyFileTo(
  source: string,
  options: { open: boolean; title: string },
) {
  if (!fs || !fileSession) return
  if (!(await requireServer(options.title))) return
  const newBase = await askForName(source, {
    title: options.title,
    message: `Enter a name for the copy of ${source}`,
    suggested: suggestCopyName(baseName(source)),
  })
  if (newBase === null) return
  const newName = nameIn(folderOf(source), newBase)
  try {
    // Writing over a deleted file's name discards the history that made it
    // recoverable, the same way a rename onto it would (#42).
    if (!(await confirmDiscardingHistory(newName))) return
    if (await refuseTakenName(newName)) return

    // A binary file is never in the editor, so it is always copied byte for byte
    // (#385).
    if (isBinaryName(source)) {
      await fs.saveBytes(newName, await fs.loadBytes(source))
    } else {
      await fs.saveFile(newName, await fs.loadFile(source))
    }
  } catch (e) {
    reportError(e, `Could not copy ${source}`)
    return
  }
  if (options.open) {
    await switchToFile(newName)
  } else {
    await refreshFileDrawer()
  }
}

/**
 * Suggests "foo-copy.scm" for "foo.scm", so the prompt opens on a name that is
 * already free rather than on one that is taken.
 */
function suggestCopyName(source: string): string {
  const [stem, suffix] = splitName(source)
  return `${stem}-copy${suffix}`
}

function handleSaveAs() {
  const file = currentFile.value
  if (file === null) return
  // Scamper autosaves, so the original is already up to date on disk and "save
  // as" is really "make a copy and work on that" -- which is what it does.
  void copyFileTo(file, { open: true, title: 'Save as' })
}

function handleDuplicate(target: string) {
  void copyFileTo(target, { open: false, title: 'Duplicate file' })
}

/** What stands for a new project where one is chosen. None has that id. */
const NEW_PROJECT = ''

/** @returns the name of a project, with who can see what is put there */
const labelOf = (project: ProjectEntry) =>
  isPrivate(project) ? project.name : `${project.name} (${whoHas(project)})`

/** Copies a file to another project, where it is in no folder. */
async function handleCopyToProject(filename: string) {
  const here = backend?.project
  if (here === undefined || !(await requireServer('Copying a file'))) return
  const base = baseName(filename)
  try {
    const others = (await projects.list())
      .filter(({ id, role, isArchived }) => id !== here.id && role !== 'view' && !isArchived)
    const chosen = await modalChoice({
      title: 'Copy to a project',
      message: `Choose the project for a copy of ${base}`,
      choices: [
        ...others.map((project) => ({ value: project.id, label: labelOf(project) })),
        { value: NEW_PROJECT, label: 'A new project…' },
      ],
      confirmLabel: 'Copy',
    })
    if (chosen === null) return
    const newName = chosen === NEW_PROJECT ? await askForProjectName(NEW_PROJECT_PROMPT) : ''
    if (newName === null) return

    // What is copied is the file as it was saved.
    if (filename === currentFile.value) await fileSession?.finishOpenFile()
    const files = { project: here.id, folder: folderOf(filename), names: [filename] }
    let id = chosen
    if (chosen === NEW_PROJECT) id = await projects.create(newName, files)
    else await projects.copyFiles(chosen, files)

    const name = others.find((project) => project.id === chosen)?.name ?? newName
    const isWanted = await modalConfirm({
      title: `Copied ${base}`,
      message: `The project ${name} has its own copy of ${base} now. Do you want to go there?`,
      confirmLabel: 'Open That Project',
      cancelLabel: 'Stay Here',
    })
    if (isWanted) await leaveTo(addressWith(id))
  } catch (e) {
    reportError(e, `Could not copy ${filename}`)
  }
}

/**
 * Downloads `target`: the open file as it appears in the editor, any other file
 * as it is stored.
 *
 * The open file comes from the editor rather than from storage, which differs
 * in two ways and both are improvements. Online it hands over what the student
 * is looking at instead of the last version that reached the server -- which is
 * what "download" was always taken to mean. Offline it works at all: everything
 * else that touches a file is refused, so this is the only way to get work off a
 * machine that cannot save. A stopgap until a signed-in user's files are
 * mirrored locally (#364), and deliberately not extended to the zip export or to
 * the other files here, both of which have to read storage and so genuinely need
 * the server.
 */
async function handleDownload(target: string) {
  // A binary file is never in the editor, which would also hand over a broken
  // file if not all of it is text.
  const isInEditor = target === currentFile.value && isEditorLoaded() &&
    !isBinaryName(target) && !isCurrentFileReadOnly.value
  if (!isInEditor) {
    if (!fs) return
    if (!(await requireServer('Downloading a file'))) return
    try {
      // As bytes, since a file need not be text (#385).
      download(target, new Blob([await fs.loadBytes(target)]))
    } catch (e) {
      reportError(e, `Could not download ${target}`)
    }
    return
  }
  // Best effort, so the copy kept on the server matches the copy taken away.
  // It declines by itself while offline -- which is the case this exists for.
  await saveCurrentFile()
  download(target, new Blob([editor().getDoc()]))
}

// An archive can take a moment to build, and the button stays clickable while
// it does; the flag keeps a second click from starting a second export.
let isArchiving = false

// Downloads every file in the drawer as one zip archive (issue #42).
async function handleArchive() {
  if (!fs || isArchiving) return
  if (!(await requireServer('Exporting your files'))) return
  const ok = await modalConfirm({
    title: 'Export files',
    message: 'Download all files of this project as a zip archive?',
    confirmLabel: 'Download',
  })
  if (!ok) return
  isArchiving = true
  try {
    // Autosave writes no other file that is read here.
    await saveCurrentFile()
    download(archiveFilename(project.value?.name), await buildArchive(fs))
  } catch (e) {
    await modalAlert({
      title: 'Export failed',
      message: `Your files could not be exported.\n\n${e instanceof Error ? e.message : String(e)}`,
    })
  } finally {
    isArchiving = false
  }
}

// Opens the file's saved history (issue #42). Browsing deliberately saves
// nothing: the editor's contents are shown as their own "current" row, so
// recording them here would only add an entry identical to it. Restoring is
// what pins state, since that is when there is something to lose.
async function handleHistory(target?: string) {
  if (!fileHistory) return
  if (!(await requireServer('Browsing file history'))) return
  let histories: HistoryFile[]
  try {
    histories = await fileHistory.list()
  } catch (e) {
    reportError(e, 'Could not open the file history')
    return
  }
  // A named file is the one whose menu this was opened from; otherwise the
  // toolbar button opens on whatever is being edited.
  const focus = target ?? currentFile.value
  // A file with nothing recorded yet still belongs in the picker: it is the
  // one the student is looking at.
  historyFiles.value =
    focus !== null && !histories.some((h) => h.filename === focus)
      ? [{ filename: focus }, ...histories]
      : histories
  if (historyFiles.value.length === 0) {
    await modalAlert({
      title: 'File history',
      message: 'No file has a saved history yet.',
    })
    return
  }
  // Deleting a file leaves nothing open, which is precisely when a student
  // reaches for the history -- so fall back to the first file that has one.
  if (await showHistoryOf(focus ?? historyFiles.value[0].filename)) showHistory.value = true
}

// Counts what the modal is asked to show, so that an answer that is late can be told.
let historyRequest = 0

/** Loads `filename`'s history into the modal. @returns whether it is there now */
async function showHistoryOf(filename: string): Promise<boolean> {
  if (!fileHistory) return false
  const request = ++historyRequest
  historyFile.value = filename
  historySelected.value = null
  let snapshots: SnapshotRef[]
  try {
    snapshots = (await fileHistory.index(filename)).snapshots
  } catch (e) {
    if (historyRequest !== request) return false
    // Rather than an empty list, which would say that nothing was ever saved.
    handleHistoryClose()
    if (await requireServer('Browsing file history')) {
      reportError(e, `Could not list the saved versions of ${filename}`)
    }
    return false
  }
  // The picker may have moved on while this read was in flight -- arrowing
  // through a <select> fires one change per key. The newest selection wins,
  // not the read that happens to finish last, or the modal would show one
  // file's versions under another file's name and restore them onto it.
  if (historyRequest !== request) return false
  historySnapshots.value = snapshots
  // Only the open file has a "current" version to compare against; another
  // file's history is browsed on its own.
  historyContents.value =
    filename === currentFile.value && isEditorLoaded() ? editor().getDoc() : null
  return true
}

// As above, for the version that is shown.
let previewRequest = 0

/**
 * Loads the contents of the version the browser just selected. Guarded the same
 * way `showHistoryOf` is: the next pick can come before the read is done, and the
 * newest has to win rather than whichever read lands last.
 */
async function handleSelectSnapshot(snapshot: SnapshotRef | null) {
  const request = ++previewRequest
  if (!fileHistory || snapshot === null) {
    historySelected.value = null
    return
  }
  const filename = historyFile.value
  historySelected.value = null
  let contents: string | null
  try {
    contents = await fileHistory.read(filename, snapshot.id)
  } catch {
    contents = null
  }
  if (previewRequest !== request || historyFile.value !== filename) return
  historySelected.value = contents
}

function handleHistoryClose() {
  historyRequest++
  showHistory.value = false
  historyFiles.value = []
  historySnapshots.value = []
  historySelected.value = null
}

/** Deletes the history of the deleted file being shown, for good, after asking. */
async function handleForgetHistory() {
  const filename = historyFile.value
  if (!fileHistory || !(await requireServer('Deleting a history'))) return
  const isWanted = await modalConfirm({
    title: 'Delete for good',
    message:
      `This deletes every saved version of ${filename}. The file is deleted already, so ` +
      'nobody can bring it back after that.',
    confirmLabel: 'Delete for Good',
    danger: true,
  })
  if (!isWanted) return
  try {
    await fileHistory.forget(filename)
  } catch (e) {
    handleHistoryClose()
    reportError(e, `Could not delete the history of ${filename}`)
    return
  }
  historyFiles.value = historyFiles.value.filter((file) => file.filename !== filename)
  const next = historyFiles.value.at(0)
  if (next === undefined) handleHistoryClose()
  else await showHistoryOf(next.filename)
}

// Restores a snapshot by editing the document rather than reloading it, so the
// restore is undoable and keeps the cursor. Both the version being left and the
// one being restored are pinned in the history, so a restore never costs the
// student the state they were in.
async function handleRestoreSnapshot(snapshot: SnapshotRef) {
  if (!backend || !fs || !fileSession || !fileHistory) return
  // The modal is only opened while the server is reachable, but it stays open
  // across a drop -- so the click that restores has to check again.
  if (!(await requireServer('Restoring a saved version'))) return
  const filename = historyFile.value

  try {
    // Read before closing rather than trusting the preview to have loaded: the
    // button is live as soon as a version is picked, and a snapshot can age out
    // of a long history between listing it and restoring it.
    const contents = await fileHistory.read(filename, snapshot.id)
    handleHistoryClose()
    if (contents === null) {
      await modalAlert({
        title: 'Restore failed',
        message: 'That saved version is no longer available.',
      })
      return
    }

    // What is stored, since the editor has only the text of it. A deleted file has
    // nothing to keep, also if it is still open here.
    await populateFileDrawer()
    const isThere = await backend.fs.fileExists(filename)
    const replaced = isThere ? textOf(await backend.fs.loadBytes(filename)) : null
    if (replaced === undefined && !(await mayLose(filename))) return

    if (filename !== currentFile.value || isCurrentFileReadOnly.value) {
      // Recovering another file, possibly one that was deleted, or one that the editor
      // only shows: write it back and open it, so the student lands in what they
      // recovered. Saving marks its history as no longer deleted.
      //
      // Pin what the file holds first, exactly as the open-file branch below
      // does. A save inside the merge window reaches disk without becoming a
      // snapshot, so without this the overwrite could take those contents off
      // both disk and timeline.
      if (typeof replaced === 'string') {
        await fileHistory.record(filename, replaced, new Date(), { force: true })
      }
      await fs.saveFile(filename, contents)
      await switchToFile(filename)
      await fileSession.getOpenFile()?.pin()
      return
    }

    const openFile = fileSession.getOpenFile()
    if (openFile === null) return
    stopRuns()
    await openFile.pin()
    // That pin is what makes a restore safe to undo, and offline it does not
    // happen. Replacing the document anyway would trade the student's unsaved
    // work for an old version that cannot be written back either, so check again
    // in the gap the save just opened.
    if (!(await requireServer('Restoring a saved version'))) return
    // Nor if the save was refused, and then this throws.
    await fileSession.finishOpenFile()
    // The student may have opened another file meanwhile.
    if (fileSession.getOpenFile() !== openFile) return
    editor().replaceDoc(contents)
    await openFile.pin()
  } catch (e) {
    // Reaches here when the server goes away mid-restore, which reportError
    // turns into the offline notice.
    reportError(e, 'Could not restore that version')
  }
}

/** @returns the text that `contents` are, or undefined if not all of them are text */
function textOf(contents: Bytes): string | undefined {
  try {
    return new TextDecoder('utf-8', { fatal: true }).decode(contents)
  } catch {
    return undefined
  }
}

/** Asks about restoring over a file that is not text, which is all a history keeps. */
function mayLose(filename: string): Promise<boolean> {
  return modalConfirm({
    title: 'Restore without keeping the current version?',
    message:
      `Not all of what is in ${filename} now is text, so its history cannot keep it. ` +
      'If you still need it, download the file first.',
    confirmLabel: 'Restore',
    danger: true,
  })
}

/** @param find text to go to in the file, for one the drawer's search found */
async function handleSelectFile(filename: string, find?: string) {
  if (isLoadingFile) return
  // In the open file, that is a place to go to rather than a file to load.
  if (find !== undefined && filename === currentFile.value) {
    selectText(find)
    moveToEditor()
    return
  }
  // Switching forces a save of the outgoing file first (#238), which offline
  // cannot happen -- so the edit sitting in the editor would be dropped on the
  // way to a file that then fails to load. Refuse both halves at once.
  if (!(await requireServer('Opening another file'))) return
  await switchToFile(filename, { find })
}

/** Reads a file for the drawer's search, with any edits not saved yet. */
async function handleReadFile(filename: string): Promise<string> {
  if (!fs) throw new Error('FileSystem not initialized')
  return fs.loadFile(filename)
}

// ---------- page lifecycle handlers ----------

async function handleVisibilityChange() {
  if (document.visibilityState === 'hidden') await saveCurrentFile()
}

let isPageHidden = false

async function handlePageHide() {
  isPageHidden = true
  await saveCurrentFile()
  // eslint-disable-next-line @typescript-eslint/no-unnecessary-condition -- it can be back
  if (!isPageHidden) return
  // The page may be frozen for the back/forward cache rather than destroyed,
  // so hand the lock back and re-acquire if we are restored. Pairing the two
  // is correct whether or not a frozen page keeps its lock.
  releaseTab()
}

// Only one tab at a time works with files that are in this browser.
const oneTab = useOneTab({
  async handOver() {
    // Which can open a file, or make one.
    await starting?.catch(() => undefined)
    stopPrograms()
    const name = currentFile.value
    try {
      await fileSession?.finishOpenFile()
    } catch {
      return name ?? 'your file'
    }
    letGoOfFiles()
    return null
  },
  letGo: letGoOfFiles,
  reload: () => { window.location.reload() },
})

/** Stops everything that could change a file, or that shows what one held. */
function stopPrograms() {
  stopRuns()
  session.stopEverything()
  repl.close()
}

function letGoOfFiles() {
  stopPrograms()
  discardOpenFile()
}

/**
 * @returns whether other tabs have to leave the files alone that this one works with. No
 *          other has files that are only in the page, and there the browser may refuse the
 *          lock as well (#915).
 */
const isOnlyTab = () => !isInMemory.value && unsavedEdits === null

/** Waits until this tab may work with the files, and tells other tabs about it. */
async function claimTab(): Promise<void> {
  unsavedEdits?.hold()
  if (isOnlyTab()) await oneTab.claim()
}

function releaseTab() {
  oneTab.release()
  unsavedEdits?.release()
}

async function handlePageShow(e: PageTransitionEvent) {
  isPageHidden = false
  // Only a bfcache restore needs this; a fresh load acquires in onMounted.
  if (!e.persisted || oneTab.elsewhere.value !== null) return
  // Its old text could go into the history on top of what another tab saves, so it is
  // closed then, unless it has edits that are stored nowhere else.
  const isStored = (fileSession?.getOpenFile()?.state ?? 'saved') === 'saved'
  if (isStored && isOnlyTab() && !(await oneTab.isFree())) {
    oneTab.lose()
    return
  }
  await claimTab()
  // Another tab can have edited the files in this browser meanwhile.
  void takeNewerVersion()
}

function handleBeforeUnload(e: BeforeUnloadEvent) {
  // Asked before any await, since the browser only heeds an answer given at once.
  const state = fileSession?.getOpenFile()?.state
  const isUnsaved = saveProblem.value !== null || state === 'kept' ||
    // The connection can be dead without anyone having noticed so far.
    (state === 'saving' && unsavedEdits?.isKeeping === false)
  const isLost = isInMemory.value && files.value.length > 0
  if ((isUnsaved || isLost) && !isRestarting) e.preventDefault()
  // Only this once: the page can stay after all, as with the browser's Stop button.
  isRestarting = false
  void saveCurrentFile()
}

/**
 * The three commands that need a keystroke the editor cannot provide.
 *
 * All are handled at the window in the capture phase, and all preventDefault:
 *
 * - Mod+S. Scamper autosaves, but a student's reflex is to press it anyway, and
 *   unbound it fires the browser's "Save Page As" -- a download dialog for the
 *   IDE itself. That is the whole reason this exists.
 * - Mod+Enter. The conventional "run" chord in a web REPL. Capture-phase,
 *   because CodeMirror's defaultKeymap binds it to insertBlankLine and would
 *   otherwise get it first when the caret is in the editor.
 * - Mod+, opens the preferences pane (#497). Capture-phase for the same reason
 *   as the others: the comma would otherwise be typed into the editor.
 *
 * Not bound: zoom. Mod+= / Mod+- / Mod+0 are the browser's own, and taking them
 * for the editor's font size would stop a student zooming the page -- which on
 * a projector or a small laptop is the thing they actually want. View > Zoom is
 * there for the editor.
 */
function handleGlobalKeydown(e: KeyboardEvent) {
  if (!(e.metaKey || e.ctrlKey) || e.altKey) return
  // Not while a dialog is up. These are captured at the window, so without
  // this Ctrl+Enter runs the program behind an open prompt and Ctrl+S "saves"
  // in the middle of typing a filename.
  if (document.querySelector('dialog[open]') !== null) return
  if (e.key === 's' && !e.shiftKey) {
    e.preventDefault()
    void handleSave()
  } else if (e.key === 'Enter') {
    e.preventDefault()
    void session.execute()
  } else if (e.key === ',') {
    e.preventDefault()
    handlePreferences()
  }
}

// Stable wrapper refs so removeEventListener can match the same function objects.
const visibilityChangeWrapper = () => {
  void handleVisibilityChange()
}
const pageHideWrapper = () => {
  void handlePageHide()
}
const pageShowWrapper = (e: PageTransitionEvent) => {
  void handlePageShow(e)
}
const focusWrapper = () => {
  if (isLoading.value || connection.value === 'offline' || sessionLapsed.value) return
  void takeNewerVersion()
  if (!filesOnServer) return
  // What others did to the files is only told to a page that has one open.
  void refreshProject()
  void refreshFileDrawer()
}

// ---------- lifecycle ----------

/** Everything until there is something to work with. */
let starting: Promise<void> | null = null

onMounted(() => { starting = start() })

async function start() {
  if (fileServer !== null) {
    stopWatchingAccount = onAccountChange(() => {
      // Which would lose the files of this page, and they are nobody else's.
      if (!isInMemory.value) restartForAccount()
    })
  }
  await FS.initialize()
  backend = FS.getBackend()
  isInMemory.value = backend.isInMemory ?? false
  fileHistory = backend.history
  project.value = backend.project ?? null
  fs = withOpenFile(backend.fs, () => fileSession?.getOpenFile() ?? null, writeToOpenFile)
  // Programs use this one too.
  FS.setBackend({ ...backend, fs })
  if (backend.serverUrl !== undefined) {
    projects = new ServerProjects(backend.serverUrl)
    liveFiles = new LiveFiles(
      backend.serverUrl,
      backend,
      () => { reportServerError(new NotSignedInError()) },
      (isCutOffNow) => {
        isCutOff.value = isCutOffNow
        if (!isCutOffNow) void takeNewerVersion()
      },
    )
  }
  fileSession = new FileSession(
    backend,
    {
      onSaveError: (error) => {
        // Whatever the student did that needs the file saved says so itself.
        if (noteServerError(error)) return
        // Only the first time, since autosave tries again every few seconds.
        const isNew = saveProblem.value === null
        saveProblem.value = { filename: currentFile.value ?? '', reason: error.message }
        // It can be that the project is gone, which has a message of its own.
        if (isNew) {
          void refreshProject().then(() => {
            if (saveProblem.value !== null) void announceSaveProblem()
          })
        }
      },
      onSaved: () => {
        saveProblem.value = null
        showFileStatus()
      },
      onChange: showOpenFile,
      onEnded: (file) => {
        ended = file
        void handleEnded()
      },
      onProjectChanged: () => {
        void refreshProject()
        void refreshFileDrawer()
      },
      liveFiles,
      unsavedEdits,
    },
  )

  // Back online, the open file connects at once rather than at the next try, and then
  // everything is done that needs the server.
  stopWatchingConnection = Connectivity.onConnectionChange((state) => {
    showFileStatus()
    if (state !== 'online') return
    offlineAnnounced = false
    liveFiles?.reconnect()
    void saveCurrentFile()
      .then(async () => {
        // Not while starting, which does it too.
        if (isLoading.value) return
        await bringBackEdits()
        await refreshProject()
        await refreshFileDrawer()
      })
      .then(takeNewerVersion)
  })

  await claimTab()

  // visibilitychange is a document event; pagehide/pageshow fire at the window
  // and never reach a document listener.
  document.addEventListener('visibilitychange', visibilityChangeWrapper)
  window.addEventListener('pagehide', pageHideWrapper)
  window.addEventListener('pageshow', pageShowWrapper)
  window.addEventListener('beforeunload', handleBeforeUnload)
  // How a student who was at another computer or on another page usually comes back.
  window.addEventListener('focus', focusWrapper)
  window.addEventListener('keydown', handleGlobalKeydown, { capture: true })

  await loadConfig()

  // Everything that reaches for the file system is inside the try, because
  // startup is the one moment where an unreachable server used to be fatal:
  // these run before `isLoading` is cleared, so a rejection here left the
  // loading screen up forever with nothing said -- the exact dead end the
  // offline state exists to replace. The IDE opens instead, empty and honest.
  try {
    await populateFileDrawer()

    if (config.lastOpenedFilename !== null) {
      if (await fs.fileExists(config.lastOpenedFilename)) {
        // TODO: re-enable once we have a better handle on large-file loading
        // await switchToFile(config.lastOpenedFilename)
      } else {
        changeConfig({ lastOpenedFilename: null })
      }
    }
  } catch (e) {
    if (!reportServerError(e)) {
      displayError(`Could not list your files: ${e instanceof Error ? e.message : String(e)}`)
    }
    // An unreachable server is not a fault: fall through, open the IDE, and let
    // the heartbeat pick things up when it returns. Anything else is real, and
    // is on the loading screen -- so stop here rather than clearing that screen
    // on the next line.
    if (!isUnreachable(e)) return
  }
  // Before a file can be opened, which would show it without them.
  if (connection.value === 'online') await bringBackEdits()

  isLoading.value = false
  Scamper.getInstance().calibrateScheduler()

  showPatchNotesIfNeeded()
  await openOnArrival()
  await offerLocalFiles()
  await shareOnArrival()
}

let paneObserver: ResizeObserver | null = null

onMounted(() => {
  const el = contentAreaRef.value
  if (el === null) return
  const measure = () => {
    // A width of zero means the pane has not been laid out yet, not that it is
    // narrow -- so hold the wide layout rather than flashing the tabs up and
    // taking them away again on the next frame.
    const width = el.clientWidth
    isCompact.value = width > 0 && width < COMPACT_PANE_WIDTH
  }
  paneObserver = new ResizeObserver(measure)
  paneObserver.observe(el)
  measure()
})

onUnmounted(() => {
  paneObserver?.disconnect()
  fileSession?.getOpenFile()?.close()
  liveFiles?.close()
  if (backend !== null) FS.setBackend(backend)
  stopWatchingConnection?.()
  stopWatchingAccount?.()
  Connectivity.stop()
  session.abandonRun()
  // The REPL's handlers outlive its entries by design -- a timer an entry
  // started keeps firing -- so the window going away has to be what ends them.
  repl.close()
  document.removeEventListener('visibilitychange', visibilityChangeWrapper)
  window.removeEventListener('pagehide', pageHideWrapper)
  window.removeEventListener('pageshow', pageShowWrapper)
  releaseTab()
  window.removeEventListener('beforeunload', handleBeforeUnload)
  window.removeEventListener('focus', focusWrapper)
  window.removeEventListener('keydown', handleGlobalKeydown, { capture: true })
})
</script>

<template>
  <NoticeBar />
  <div class="ide-app">
    <!-- The first thing Tab reaches: the file drawer and the menu bar sit
         between the top of the page and the editor, and a keyboard user who
         came here to write code should not have to walk past them. -->
    <a class="skip-link" href="#panel-editor" @click="panels.reveal('editor')">
      Skip to the editor
    </a>
    <aside v-show="isSidebarVisible" class="sidebar-wrapper" aria-label="Files">
      <IdeSidebar
        :files="files"
        :folders="folders"
        :is-busy="isChangingFolder"
        :is-view-only="isViewOnly"
        :is-in-memory="isInMemory"
        :is-in-browser="!filesOnServer && !isInMemory"
        :current-file="currentFile"
        :has-server="hasServer"
        :can-sign-in="canSignIn"
        :signed-in-as="signedInAs"
        :connection="connection"
        :unsaved-file="saveProblem?.filename"
        :notice="cutOffNotice"
        :sign-in="openSignIn"
        :sign-out="handleSignOut"
        :create="handleCreate"
        :create-folder="handleCreateFolder"
        :move="handleMove"
        :move-drop="handleMoveDrop"
        :rename-folder="handleRenameFolder"
        :delete-folder="handleDeleteFolder"
        :rename="handleRename"
        :duplicate="handleDuplicate"
        :copy-to-project="isInMemory ? undefined : handleCopyToProject"
        :share-file="canShare && project?.isScratch ? handleShareFile : undefined"
        :delete-file="handleDelete"
        :download="handleDownload"
        :archive="handleArchive"
        :history="handleHistory"
        :select-file="handleSelectFile"
        :read-file="handleReadFile"
        :upload="handlePickUpload"
        :file-drop="handleFileDrop"
      />
    </aside>
    <main class="ide-main">
      <IdeMenuBar
        :version="appVersion"
        :project="project"
        :leave-to="isInMemory ? undefined : leaveTo"
        :can-share="canShare"
        :share="handleShare"
        :current-file="currentFile"
        :has-server="hasServer"
        :can-sign-in="canSignIn"
        :signed-in-as="signedInAs"
        :is-sidebar-visible="isSidebarVisible"
        :recent-files="recentFiles"
        :folders="folders"
        :create="handleCreate"
        :create-folder="handleCreateFolder"
        :move="handleMove"
        :copy-to-project="isInMemory ? undefined : handleCopyToProject"
        :upload="handlePickUpload"
        :save="handleSave"
        :save-as="handleSaveAs"
        :close-file="handleCloseFile"
        :rename="handleRename"
        :delete-file="handleDelete"
        :download="handleDownload"
        :archive="handleArchive"
        :history="handleHistory"
        :select-file="handleSelectFile"
        :sign-in="openSignIn"
        :sign-out="handleSignOut"
        :panel-placement="panelPlacement"
        :toggle-sidebar="toggleSidebar"
        :can-step="canStep"
        :is-stepping="isCollectingTrace"
        :step-statement="handleStepStatement"
        :open-repl="handleOpenRepl"
        :show-ast="handleShowAst"
        :show-values="handleShowValues"
        :show-environment="handleShowEnvironment"
        :show-debug-console="handleShowDebugConsole"
        :preferences="handlePreferences"
        :about="handleAbout"
        :whats-new="handleWhatsNew"
      />
      <IdeHeader
        :can-step="canStep"
        :is-stepping="isCollectingTrace"
        :live-status="liveStatus"
        :can-run="isRunnableFile"
        :is-repl-in-view="isReplInView"
        :save-state="saveState"
        :others="fileStatus?.others"
        @toggle-sidebar="toggleSidebar"
        @step-statement="handleStepStatement"
        @open-repl="handleOpenRepl"
        @show-ast="handleShowAst"
        @show-values="handleShowValues"
        @show-environment="handleShowEnvironment"
      />
      <!-- Editor, output, values, debug console, trace, REPL, syntax tree and
           environment are all panels: the editor and the output are docked
           side by side by default with the others floating over them, and any
           of them can be docked, tabbed or floated from there. Too narrow to
           float anything and the dock tabs them all together instead. -->
      <div ref="contentAreaRef" class="content-area">
        <!-- Kept as they are while they are not on the page, see `showSignInDialog`. -->
        <KeepAlive>
          <PanelDock
            v-if="!arePanelsOff"
            :labels="panelLabels"
            :closeable="['values', 'debug', 'trace', 'repl', 'ast', 'env']"
            :output-news="outputNews"
            @close="handlePanelClose"
          >
            <PanelFrame id="editor" title="Source">
              <CodeMirrorEditor
                :filename="currentFile"
                :binary-file="binaryFile"
                @dirty="makeDirty"
                @cursor-change="handleCursorChange"
                @save="handleSave"
              />
              <CodeProblems
                v-if="isRunnableFile"
                :problems="codeProblems"
                :is-open="problemsPane.isOpen.value"
                @toggle="problemsPane.toggle()"
                @mark="handleMarkError"
                @go-to="handleGoToCode"
              />
              <StartHere
                v-if="currentFile === null"
                :has-files="files.length > 0"
                :is-view-only="isViewOnly"
                :is-out-of-reach="files.length === 0 && connection === 'offline'"
                @create="handleCreate()"
                @open-example="handleOpenExample"
                @upload="handlePickUpload()"
              />
            </PanelFrame>
            <PanelFrame id="output" v-slot="{ isNamed }" title="Output">
              <ResultsPane
                ref="resultsRef"
                :is-dirty="isDirty"
                :is-run-coming="liveStatus === 'pending'"
                :failure="session.failure.value"
                :has-title="!isNamed"
                @mark-error="handleMarkError"
                @go-to-error="handleGoToCode"
              />
            </PanelFrame>
            <PanelFrame
              v-if="values.snapshot.value !== null"
              id="values"
              title="Values"
              closeable
              @close="handleValuesClose"
            >
              <ValuesWindow
                :snapshot="values.snapshot.value"
                :is-stale="values.isStale.value"
                @choose-example="(example: number) => void values.chooseExample(example)"
              />
            </PanelFrame>
            <PanelFrame
              v-if="debugConsole.isOpen.value"
              id="debug"
              title="Debug Console"
              closeable
              @close="handleDebugConsoleClose"
            >
              <DebugConsole :entries="debugConsole.entries.value" />
            </PanelFrame>
            <PanelFrame
              v-if="trace !== null"
              id="trace"
              title="Step"
              closeable
              @close="handleTraceClose"
            >
              <TraceWindow
                v-model:index="traceIndex"
                :source="trace.source"
                :steps="trace.steps"
                :truncated="trace.truncated"
              />
            </PanelFrame>
            <PanelFrame
              v-if="repl.session.value !== null"
              id="repl"
              title="REPL"
              closeable
              @close="handleReplClose"
            >
              <ReplWindow
                :entries="repl.entries.value"
                :banner="repl.banner.value"
                :is-busy="repl.isBusy.value"
                :is-stale="repl.isStale.value"
                :is-stepping="isCollectingTrace"
                :context="repl.context.value"
                :folder="repl.folder.value"
                :history="repl.history.value"
                @submit="(text: string) => void repl.submit(text)"
                @interrupt="repl.interrupt"
                @restart="() => void handleReplRestart()"
                @step="(entry: ReplEntry) => void handleStepReplEntry(entry)"
              />
            </PanelFrame>
            <PanelFrame
              v-if="syntaxTree.snapshot.value !== null"
              id="ast"
              title="Syntax Tree"
              closeable
              @close="handleAstClose"
            >
              <AstWindow
                :snapshot="syntaxTree.snapshot.value"
                :is-stale="syntaxTree.isStale.value"
                @select="handleGoToCode"
                @refresh="handleAstRefresh"
              />
            </PanelFrame>
            <PanelFrame
              v-if="environment.isOpen.value"
              id="env"
              title="Environment"
              closeable
              @close="handleEnvironmentClose"
            >
              <EnvironmentWindow :bindings="environment.bindings.value" />
            </PanelFrame>
          </PanelDock>
        </KeepAlive>
        <!-- Outside the dock rather than inside it. In the dock it shared a
             corner and a z-index with the windows it lists, so a window could
             cover its own way back. Here that is impossible, and the dock
             shrinks by the strip's height so clamp() keeps windows above it. -->
        <div v-if="minimizedWindows.length > 0" class="window-taskbar">
          <button
            v-for="window in minimizedWindows"
            :key="window.id"
            type="button"
            class="taskbar-button"
            :data-panel-taskbar="window.id"
            @click="restoreWindow(window.id)"
          >
            <i class="fa-solid fa-window-maximize" aria-hidden="true"></i>
            <span>
              {{ window.label }}
              <NewsMark v-if="window.id === 'output' && outputNews" :news="outputNews" />
            </span>
          </button>
        </div>
      </div>
      <!-- With a new element each time, or the same words would not be said again. -->
      <p class="sr-only" aria-live="polite">
        <span :key="said.times">{{ said.text }}</span>
      </p>
      <IdeStatusBar
        :line="cursorStatus.line"
        :column="cursorStatus.column"
        :path="cursorStatus.path"
        :read-only="isCurrentFileReadOnly"
        :is-text="currentFile !== null && fileKindOf(currentFile) === 'text'"
        :is-empty="currentFile === null || binaryFile !== null"
      />
    </main>
  </div>
  <div v-show="isLoading" class="loading">
    <div v-if="oneTab.elsewhere.value === null" class="loading-content">
      {{ loadingContent }}
    </div>
  </div>
  <OtherTab
    v-if="oneTab.elsewhere.value !== null"
    :elsewhere="oneTab.elsewhere.value"
    :unsaved="oneTab.unsaved.value"
    :is-asking="oneTab.isAsking.value"
    @use="oneTab.useHere"
  />
  <SignInModal
    :open="showSignIn"
    :methods="signInMethods"
    :busy="signInBusy"
    :error="signInError"
    :note="signInNote"
    :progress="isCopying ? 'Copying your files into your account…' : ''"
    @password="handleSignInPassword"
    @close="closeSignIn"
  />
  <ShareDialog
    v-if="sharing !== null && project !== null"
    :project="project"
    :projects="sharing"
    :on-change="refreshProject"
    :on-problem="(error) => { reportError(error, 'Could not share the project') }"
    @close="sharing = null"
  />
  <ShareFileDialog
    v-if="fileToShare !== null"
    :key="fileToShare.filename"
    v-bind="fileToShare"
    :is-busy="isMovingToShare"
    @share="moveToShare"
    @close="fileToShare = null"
  />
  <ModalHost />
  <PatchNotesModal
    :open="showPatchNotes"
    :notes="patchNotesToShow"
    @close="handlePatchNotesClose"
  />
  <PreferencesModal :open="showPreferences" @close="showPreferences = false" />
  <FileHistoryModal
    v-if="showHistory"
    :open="showHistory"
    :files="historyFiles"
    :filename="historyFile"
    :snapshots="historySnapshots"
    :current-contents="historyContents"
    :selected-contents="historySelected"
    :may-forget="project === null || project.role === 'owner'"
    @close="handleHistoryClose"
    @select="showHistoryOf"
    @select-snapshot="handleSelectSnapshot"
    @restore="handleRestoreSnapshot"
    @forget="handleForgetHistory"
  />
</template>

<style scoped>
.ide-app {
  display: flex;
  flex-direction: row;
  height: 100%;
  /* Less by the notice above it, if there is one. */
  min-height: 0;
}

/*
 * Off-screen until focused, which is the standard shape: it must be the first
 * tab stop, and it must not be visible chrome the rest of the time.
 */
.skip-link {
  position: absolute;
  left: var(--space-md);
  top: var(--space-md);
  z-index: var(--z-scrim);
  padding: var(--space-md) var(--space-lg);
  background: var(--surface);
  color: var(--fg);
  border: 1px solid var(--border);
  border-radius: var(--radius-md);
  box-shadow: var(--shadow-lg);
  transform: translateY(-200%);
}

.skip-link:focus-visible {
  transform: none;
}

.sidebar-wrapper {
  width: 250px;
  flex-shrink: 0;
  border-right: 1px solid var(--border-muted);
}

.ide-main {
  flex: 1;
  min-width: 0;
  display: flex;
  flex-direction: column;
}

.content-area {
  flex: 1;
  min-height: 0;
  display: flex;
  flex-direction: column;
}

/* The dock takes the space the taskbar strip does not. */
.content-area > .dock {
  flex: 1;
  min-height: 0;
}

/*
 * Where minimized windows wait.
 *
 * A strip below the dock rather than an overlay inside it. Inside, it shared
 * both a corner and a z-index with the windows it lists, so a window could
 * cover its own way back; out here that cannot happen, it needs no z-index at
 * all, and the dock shrinks by its height so clamp() keeps windows clear of it.
 */
.window-taskbar {
  flex-shrink: 0;
  display: flex;
  gap: var(--space-xs);
  padding: var(--space-xs) var(--space-md);
  background: var(--surface-muted);
  border-top: 1px solid var(--border);
}

.taskbar-button {
  display: flex;
  align-items: center;
  gap: var(--space-sm);
  padding: var(--space-xs) var(--space-lg);
  font: inherit;
  font-size: var(--text-md);
  background: var(--surface);
  color: var(--fg);
  border: 1px solid var(--border);
  border-radius: var(--radius-md);
  box-shadow: var(--shadow-md);
  cursor: pointer;
}

.taskbar-button:hover {
  background: var(--surface-hover);
}

.loading {
  position: fixed;
  /* Above every piece of chrome -- the menu bar (3), the header (2), floating
     windows and the taskbar (4), and the popup menus (20) -- since none of them
     create a stacking context, so a lower value would leave them clickable
     through the scrim. */
  z-index: var(--z-scrim);
  padding-top: 100px;
  left: 0;
  top: 0;
  width: 100%;
  height: 100%;
  overflow: auto;
  background-color: var(--overlay);
}

.loading-content {
  background-color: var(--modal-bg);
  margin: auto;
  padding: 20px;
  border: 1px solid var(--modal-border);
  width: 80%;
}
</style>
