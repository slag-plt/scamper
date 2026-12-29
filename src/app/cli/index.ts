import fs from 'fs'
import path from 'node:path'
import { parseArgs } from 'node:util'

import type { ScamperDiagnostic } from '../../scheme/diagnostic'
import { ConsoleOutput } from '../../lpm/output'
import { CATEGORIES, isCategory } from '../../lpm/renderers'
import { compile } from '../../scheme'
import { localBackend, setBackend } from '../../fs'
import NodeFileSystem from '../../fs/node'
import Scamper, { initialize } from '../../scamper'

////////////////////////////////////////////////////////////////////////////////

/** Prints what a program probes, apart from its output. */
const debug = (text: string) => {
  console.error(text)
}

const { values, positionals } = parseArgs({
  options: {
    help: {
      type: 'boolean',
      short: '?',
      default: false,
    },
    trace: {
      type: 'boolean',
    },
    check: {
      type: 'boolean',
      default: false,
    },
    renderer: {
      type: 'string',
      default: 'default',
    },
    folder: {
      type: 'string',
    },
    'ignore-set-renderer': {
      type: 'boolean',
      default: false,
    },
    // Define other options as needed
  },
  allowPositionals: true, // Set to true if your CLI accepts positional arguments
})

if (values.help || positionals.length !== 1) {
  console.log('Usage: scamper [options] filename')
  console.log('Options:')
  console.log('  -?, --help       Show this help message')
  console.log(
    "  --trace          Print the program's step-by-step reduction trace instead of running it",
  )
  console.log(
    '  --check          Scope-check the program and report diagnostics without running it',
  )
  console.log(
    `  --renderer KIND  Show values with these renderers: ${CATEGORIES.join(', ')}`,
  )
  console.log(
    '  --folder PATH    The folder whose files the program can use, instead of its own',
  )
  console.log(
    '  --ignore-set-renderer  Show values as if no file had used set-renderer!, as for grading',
  )
  process.exit(0)
}

if (!isCategory(values.renderer)) {
  console.error(
    `Unknown renderer "${values.renderer}": expected one of ${CATEGORIES.join(', ')}`,
  )
  process.exit(1)
}
const category = values.renderer

/** @returns where the program prints */
const newOutput = () => new ConsoleOutput({ category }, !values['ignore-set-renderer'])

const filename = positionals[0]

const src = fs.readFileSync(filename, 'utf-8')

// Wire a Node-backed file system rooted at the program's folder so
// scope checking and execution can resolve the program's sibling file imports
// (getFS() is otherwise uninitialized outside the browser -- see #287).
setBackend(
  localBackend(
    await NodeFileSystem.create(values.folder ?? path.dirname(path.resolve(filename))),
  ),
)

await initialize()

// --check: run the optional scope-check pass, report diagnostics, and exit
// without running. Exit code is non-zero if any diagnostic was reported.
if (values.check) {
  let diagnostics: ScamperDiagnostic[]
  try {
    ;({ diagnostics } = await compile(src, { scopeCheck: true }))
  } catch (e) {
    console.error(
      `${filename}: check failed: ${e instanceof Error ? e.message : String(e)}`,
    )
    process.exit(1)
  }
  for (const d of diagnostics) {
    console.error(formatDiagnostic(filename, d))
  }
  process.exit(diagnostics.length > 0 ? 1 : 0)
}

// --trace: print the program's reduction trace -- each top-level step rendered
// as a sugared expression -- instead of running it normally. This is an
// ordinary scheduled run with tracing on, so it handles everything a normal run
// does, blocking primitives and file imports included. The `--> ` marker on
// each reduction comes from the trace renderers (src/scheme/trace.ts).
if (values.trace) {
  const traceOut = newOutput()
  const traceReq = await Scamper.getInstance().execute({
    src,
    out: traceOut,
    err: traceOut,
    isTracing: true,
    debug,
  })
  if (traceReq === null) {
    process.exit(1)
  }
  await traceReq.done
  process.exit(traceOut.seenError ? 1 : 0)
}

const out = newOutput()

const request = await Scamper.getInstance().execute({
  src, out, err: out, debug
})

if (request === null) {
  process.exit(1)
}

await request.done
process.exit(out.seenError ? 1 : 0)

/** Formats a diagnostic as `file:line:col: severity [phase]: message`. */
function formatDiagnostic(file: string, d: ScamperDiagnostic): string {
  const loc = d.range
    ? `:${d.range.begin.line.toString()}:${d.range.begin.col.toString()}`
    : ''
  return `${file}${loc}: ${d.severity} [${d.phase}]: ${d.message}`
}
