// The serialized form of an LPM program, specified in docs/lpm-format.md: JSON,
// one object per op, statement and pattern, with the field names of lang.ts.
// It is how the production build ships the standard library precompiled
// (#489). Each node is rebuilt through its mk* constructor. The switches are
// exhaustive, so a new op fails to typecheck until it is handled here; a new
// field on an existing one does not, and is dropped unless added by hand.
// Either changes the encoding, so raise LPM_FORMAT_VERSION with it.

import * as L from './lang.js'
import { ICE } from './error.js'
import { Range, mkLoc, mkRange } from './range.js'
import * as U from './util.js'
import { resolveProg } from './resolve.js'

/** The version of the serialized form. Raise it on any change to an op, a field or an encoding. */
export const LPM_FORMAT_VERSION = 1

type Json = null | boolean | number | string | Json[] | JsonObject
// Undefined fields are allowed when writing: JSON.stringify leaves them out.
interface JsonObject { [key: string]: Json | undefined }

const where = 'deserializeProg'

/** @returns a short, printable description of `j`, for error messages. */
const show = (j: unknown): string =>
  j === undefined ? 'nothing' : JSON.stringify(j).slice(0, 60)

const isObject = (j: unknown): j is JsonObject =>
  typeof j === 'object' && j !== null && !Array.isArray(j)

///// Writing ////////////////////////////////////////////////////////////////////

const writeRange = (r: Range): Json =>
  [r.begin.line, r.begin.col, r.begin.idx, r.end.line, r.end.col, r.end.idx]

/** The names of the fields that are symbols in memory. No key of a map can be one of them. */
const tagName = '##scamperTag##'
const kindName = '##structKind##'

/**
 * @returns literal `v` as JSON: itself where JSON can hold it, else an escape
 * spelled as a tagged object. Tagged Scamper objects are plain data, so they
 * are written field by field.
 */
function writeValue(v: L.Value): Json {
  if (v === undefined) {
    return { [tagName]: 'void' }
  } else if (typeof v === 'number') {
    if (Number.isFinite(v) && !Object.is(v, -0)) { return v }
    return { [tagName]: 'number', value: Object.is(v, -0) ? '-0' : String(v) }
  } else if (v === null || typeof v === 'boolean' || typeof v === 'string') {
    return v
  } else if (Array.isArray(v)) {
    return v.map(writeValue)
  } else if (typeof v === 'function' || U.isClosure(v)) {
    throw new ICE('serializeProg', 'a function cannot be written as a literal')
  } else if (Object.getPrototypeOf(v) !== Object.prototype) {
    throw new ICE('serializeProg', 'a host object cannot be written as a literal')
  } else if (Object.hasOwn(v, tagName) || Object.hasOwn(v, kindName)) {
    throw new ICE('serializeProg', 'a map with the key of a tag cannot be written as a literal')
  }
  const fields = Object.entries(v).map(([k, x]) => [k, writeValue(x as L.Value)])
  return Object.fromEntries([
    ...(U.isTaggedObject(v) ? [[tagName, v[L.scamperTag]]] : []),
    ...(U.isStruct(v) ? [[kindName, v[L.structKind]]] : []),
    ...fields,
  ]) as JsonObject
}

/** Raises unless `op`'s cursor is at its start, as in every compiled program. */
function checkCursor(op: L.Let | L.Match): void {
  if (op.idx !== 0) {
    throw new ICE('serializeProg', `a running ${op.tag} cannot be written`)
  }
}

const writeBlk = (blk: L.Blk): Json => blk.map(writeOp)

function writeOp(op: L.Ops): JsonObject {
  const range = writeRange(op.range)
  switch (op.tag) {
    case 'lit':
      return { tag: op.tag, value: writeValue(op.value), range, provenance: op.provenance }
    case 'var':
      return { tag: op.tag, name: op.name, range }
    case 'cls':
      return {
        tag: op.tag, params: op.params, restParam: op.restParam, name: op.name,
        body: writeBlk(op.body), range, provenance: op.provenance,
      }
    case 'ap':
      return { tag: op.tag, numArgs: op.numArgs, range, provenance: op.provenance }
    case 'match':
      checkCursor(op)
      return {
        tag: op.tag,
        branches: op.branches.map(([p, b]) => [writePat(p), writeBlk(b)]),
        range,
      }
    case 'let':
      checkCursor(op)
      return {
        tag: op.tag,
        bindings: op.bindings.map((b) => ({
          pat: writePat(b.pat), value: writeBlk(b.value), failMsg: b.failMsg,
        })),
        body: writeBlk(op.body), range, provenance: op.provenance,
      }
    case 'if':
      return {
        tag: op.tag, thenB: writeBlk(op.thenB), elseB: writeBlk(op.elseB),
        range, provenance: op.provenance,
      }
    case 'hole':
    case 'pop-scope':
    case 'ap-spread':
    case 'push-handler':
    case 'pop-handler':
      return { tag: op.tag, range }
    case 'probe':
      throw new ICE('serializeProg', 'a probe cannot be written')
  }
}

function writeStmt(s: L.Stmt): JsonObject {
  const range = writeRange(s.range)
  switch (s.tag) {
    case 'disp':
    case 'stmtexp':
      return { tag: s.tag, expr: writeBlk(s.expr), range }
    case 'define':
      return { tag: s.tag, name: s.name, expr: writeBlk(s.expr), range }
    case 'import':
      return { tag: s.tag, name: s.name, kind: s.kind, alias: s.alias, range }
    case 'export':
      return { tag: s.tag, names: s.names, range }
  }
}

function writePat(p: L.Pat): JsonObject {
  const range = writeRange(p.range)
  switch (p.tag) {
    case 'pwild':
      return { tag: p.tag, range }
    case 'plit':
      return { tag: p.tag, value: writeValue(p.value), range }
    case 'pvar':
      return { tag: p.tag, name: p.name, range }
    case 'pctor':
      return { tag: p.tag, name: p.name, args: p.args.map(writePat), range }
    case 'pvec':
      return { tag: p.tag, args: p.args.map(writePat), range }
  }
}

/** @returns `prog` in the serialized form of docs/lpm-format.md. */
export function serializeProg(prog: L.Prog): string {
  return JSON.stringify({ lpm: LPM_FORMAT_VERSION, prog: prog.map(writeStmt) })
}

///// Reading ////////////////////////////////////////////////////////////////////

// N.B., the reader checks shape only: its input is our own build output, so a
// malformed document is an internal error, not a student's.

function field(o: JsonObject, key: string): Json {
  const v = o[key]
  if (v === undefined) {
    throw new ICE(where, `expected field "${key}" in ${show(o)}`)
  }
  return v
}

function str(o: JsonObject, key: string): string {
  const v = field(o, key)
  if (typeof v !== 'string') { throw new ICE(where, `expected "${key}" to be a string in ${show(o)}`) }
  return v
}

function optStr(o: JsonObject, key: string): string | undefined {
  return o[key] === undefined ? undefined : str(o, key)
}

function list(o: JsonObject, key: string): Json[] {
  const v = field(o, key)
  if (!Array.isArray(v)) { throw new ICE(where, `expected "${key}" to be an array in ${show(o)}`) }
  return v
}

function strs(o: JsonObject, key: string): string[] {
  return list(o, key).map((v) => {
    if (typeof v !== 'string') { throw new ICE(where, `expected "${key}" to hold strings in ${show(o)}`) }
    return v
  })
}

function obj(j: Json): JsonObject {
  if (!isObject(j)) { throw new ICE(where, `expected an object, found ${show(j)}`) }
  return j
}

function readRange(o: JsonObject): Range {
  const r = list(o, 'range')
  const ns = r.filter((n) => typeof n === 'number')
  if (ns.length !== 6 || r.length !== 6) {
    throw new ICE(where, `expected a range of six numbers in ${show(o)}`)
  }
  return mkRange(mkLoc(ns[0], ns[1], ns[2]), mkLoc(ns[3], ns[4], ns[5]))
}

const readProvenance = (o: JsonObject): L.Provenance | undefined =>
  optStr(o, 'provenance') as L.Provenance | undefined

const specials: Record<string, number> = {
  Infinity: Infinity, '-Infinity': -Infinity, NaN: NaN, '-0': -0,
}

function readValue(j: Json): L.Value {
  if (j === null || typeof j !== 'object') {
    return j
  } else if (Array.isArray(j)) {
    return j.map(readValue)
  } else if (j[tagName] === 'void') {
    return undefined
  } else if (j[tagName] === 'number') {
    const name = str(j, 'value')
    if (!Object.hasOwn(specials, name)) { throw new ICE(where, `expected a special number in ${show(j)}`) }
    return specials[name]
  }
  const { [tagName]: tag, [kindName]: kind, ...fields } = j
  return {
    ...(tag === undefined ? {} : { [L.scamperTag]: tag }),
    ...(kind === undefined ? {} : { [L.structKind]: kind }),
    ...Object.fromEntries(Object.entries(fields).map(([k, x]) => [k, readValue(x ?? null)])),
  }
}

const readBlk = (j: Json): L.Blk => {
  if (!Array.isArray(j)) { throw new ICE(where, `expected a block, found ${show(j)}`) }
  return j.map(readOp)
}

function readOp(j: Json): L.Ops {
  const o = obj(j)
  const range = readRange(o)
  const tag = str(o, 'tag')
  switch (tag) {
    case 'lit':
      return U.mkLit(readValue(field(o, 'value')), range, readProvenance(o))
    case 'var':
      return U.mkVar(str(o, 'name'), range)
    case 'cls':
      return U.mkCls(strs(o, 'params'), readBlk(field(o, 'body')), optStr(o, 'name'),
        range, optStr(o, 'restParam'), readProvenance(o))
    case 'ap': {
      const numArgs = field(o, 'numArgs')
      if (typeof numArgs !== 'number') { throw new ICE(where, `expected "numArgs" to be a number in ${show(o)}`) }
      return U.mkAp(numArgs, range, readProvenance(o))
    }
    case 'match':
      return U.mkMatch(list(o, 'branches').map((b) => {
        if (!Array.isArray(b) || b.length !== 2) { throw new ICE(where, `expected a [pattern, block] branch, found ${show(b)}`) }
        return [readPat(b[0]), readBlk(b[1])]
      }), range)
    case 'let':
      return U.mkLet(list(o, 'bindings').map((b) => {
        const bo = obj(b)
        return { pat: readPat(field(bo, 'pat')), value: readBlk(field(bo, 'value')), failMsg: optStr(bo, 'failMsg') }
      }), readBlk(field(o, 'body')), range, 0, readProvenance(o))
    case 'if':
      return U.mkIf(readBlk(field(o, 'thenB')), readBlk(field(o, 'elseB')), range, readProvenance(o))
    case 'hole':
      return U.mkHole(range)
    case 'pop-scope':
      return U.mkPopScope(range)
    case 'ap-spread':
      return U.mkApSpread(range)
    case 'push-handler':
      return U.mkPushHandler(range)
    case 'pop-handler':
      return U.mkPopHandler(range)
    default:
      throw new ICE(where, `unknown op "${tag}"`)
  }
}

function readStmt(j: Json): L.Stmt {
  const o = obj(j)
  const range = readRange(o)
  const tag = str(o, 'tag')
  switch (tag) {
    case 'disp':
      return U.mkDisp(readBlk(field(o, 'expr')), range)
    case 'stmtexp':
      return U.mkStmtExp(readBlk(field(o, 'expr')), range)
    case 'define':
      return U.mkDefine(str(o, 'name'), readBlk(field(o, 'expr')), range)
    case 'import': {
      const kind = str(o, 'kind')
      if (kind !== 'builtin' && kind !== 'file') { throw new ICE(where, `unknown import kind "${kind}"`) }
      return U.mkImport(str(o, 'name'), kind, range, optStr(o, 'alias'))
    }
    case 'export':
      return U.mkExport(strs(o, 'names'), range)
    default:
      throw new ICE(where, `unknown statement "${tag}"`)
  }
}

function readPat(j: Json): L.Pat {
  const o = obj(j)
  const range = readRange(o)
  const tag = str(o, 'tag')
  switch (tag) {
    case 'pwild':
      return U.mkPWild(range)
    case 'plit':
      return U.mkPLit(readValue(field(o, 'value')), range)
    case 'pvar':
      return U.mkPVar(str(o, 'name'), range)
    case 'pctor':
      return U.mkPCtor(str(o, 'name'), list(o, 'args').map(readPat), range)
    case 'pvec':
      return U.mkPVec(list(o, 'args').map(readPat), range)
    default:
      throw new ICE(where, `unknown pattern "${tag}"`)
  }
}

/** @returns the program `text` holds, which must be in this version's serialized form. */
export function deserializeProg(text: string): L.Prog {
  let doc: Json
  try {
    doc = JSON.parse(text) as Json
  } catch (e) {
    throw new ICE(where, `not JSON: ${(e as Error).message}`)
  }
  const o = obj(doc)
  if (o.lpm !== LPM_FORMAT_VERSION) {
    throw new ICE(where, `expected LPM format version ${String(LPM_FORMAT_VERSION)}, found ${show(o.lpm)}; a stale precompiled library is rebuilt by npm run generate`)
  }
  // Loaded, so resolved, as a program codegen has just built is.
  return resolveProg(list(o, 'prog').map(readStmt))
}
