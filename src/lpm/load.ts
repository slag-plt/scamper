// The load phase: before a program's first statement runs, every file that it
// imports, itself or through another file, is read and run, each of them once.
// Its import statements then only bind the names of modules that are ready.
// A file is known by its full name, folder included, which the parser gives
// each import.

import { ErrorChannel, Module, ScamperError } from '.'
import { builtinLibs } from './builtin-registry.js'
import { Fiber } from './fiber.js'
import { folderOf } from '../fs/fs'
import * as S from '../scheme'
import { diagnosticToError } from '../scheme/diagnostic'

/** What loading needs from whoever runs the program. */
export interface LoadContext {
  err: ErrorChannel
  /** Whether the program was stopped, so that nothing more may be reported. */
  cancelled: () => boolean
  /** Runs an imported file, and says whether it ran without an error. */
  run: (module: Fiber) => Promise<boolean>
}

/** How far each file has got: a module once it has loaded. */
type Files = Map<string, Module | 'loading' | 'failed'>

/**
 * Loads the files that `fiber`'s program imports into its environment, but for
 * those already there, and reports each import that fails.
 * @param files the files of the whole program so far, which this updates
 * @returns whether every import worked, so that the program can run
 */
export async function loadImports(
  fiber: Fiber,
  ctx: LoadContext,
  files: Files = new Map(fiber.topLevelEnv.files),
): Promise<boolean> {
  const { folder } = fiber.topLevelEnv
  let allLoaded = true
  for (const { name, kind, range } of fiber.imports()) {
    const fail = (message: string) => {
      ctx.err.report(new ScamperError('Runtime', message, fiber.modName, range))
      allLoaded = false
    }
    if (kind === 'builtin') {
      if (!builtinLibs.has(name)) fail(`No such built-in library: ${name}`)
      continue
    }
    if (files.get(name) === 'loading') {
      fail(`Cannot import file "${name}" here: it is still being loaded, since it imports this file, or one that does`)
      continue
    }
    if (!files.has(name)) {
      files.set(name, 'loading')
      files.set(name, await loadFile(name, folder, ctx, files) ?? 'failed')
      if (ctx.cancelled()) return false
    }
    // N.B., a file that failed was reported when it did.
    allLoaded &&= files.get(name) !== 'failed'
  }
  fiber.topLevelEnv = fiber.topLevelEnv.withFiles(
    new Map([...files].filter((f): f is [string, Module] => f[1] instanceof Module)),
  )
  return allLoaded
}

/**
 * @param folder the folder of the whole program
 * @returns the file `name` once it has run, or undefined, having said why not.
 */
async function loadFile(
  name: string,
  folder: string,
  ctx: LoadContext,
  files: Files,
): Promise<Module | undefined> {
  try {
    const src = await readSource(name, ctx)
    if (src === undefined || ctx.cancelled()) return undefined
    const { prog, diagnostics } = await S.compile(src, { folder: folderOf(name) })
    // Each range is an offset into the module, so it says which file (#557).
    diagnostics.forEach((d) => { ctx.err.report(diagnosticToError({ ...d, modName: name })) })
    if (prog === undefined) return undefined
    // Its functions are stepped over in a trace, but it is still the student's
    // own code, so its calls keep their contract checks (see CodeOrigin).
    const fiber = new Fiber(prog, S.mkInitialEnv().withFolder(folder), 'import', name)
    if (!(await loadImports(fiber, ctx, files))) return undefined
    // An empty file has nothing to run, and cannot be scheduled (#366).
    const ran = fiber.isDone() || await ctx.run(fiber)
    return ran ? fiber.getModule() : undefined
  } catch (e) {
    // A stopped program has already said so, so nothing more is news (#577).
    if (!ctx.cancelled()) {
      ctx.err.report(e instanceof ScamperError
        ? e
        : importError(name, `failed to run: ${e instanceof Error ? e.toString() : String(e)}`))
    }
    return undefined
  }
}

/** @returns the text of the file `name`, or undefined if the program was stopped. */
async function readSource(name: string, ctx: LoadContext): Promise<string | undefined> {
  // Resolved lazily: src/fs reaches OPFS, which a test has to mock first.
  const { getFS } = await import('../fs')
  let exists: boolean
  try {
    exists = await getFS().fileExists(name)
  } catch (e) {
    // What the host has to say is worded for a student already.
    throw e instanceof ScamperError ? e : importError(name, 'could not be read!')
  }
  if (!exists) throw importError(name, 'does not exist!')
  if (ctx.cancelled()) return undefined
  try {
    return await getFS().loadFile(name)
  } catch {
    throw importError(name, 'failed to load!')
  }
}

const importError = (name: string, what: string) =>
  new ScamperError('Runtime', `Attempted to import file "${name}" but it ${what}`)
