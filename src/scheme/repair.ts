// Balances the brackets of a program that does not parse (#804), so that one
// missing bracket cannot hide the definitions after it from the language
// services. The changes made are reported as errors, so a repaired program is
// still one that does not run.
import { parser } from './generated/parser.js'

/** The keywords that open a statement, none of which can be inside another form. */
export const statementKeywords = [
  'define',
  'define-export',
  'display',
  'export',
  'import',
  'struct',
]

/** A mistake that was repaired, as an error over `[from, to)` of the source. */
export interface Repair {
  message: string
  from: number
  to: number
}

/** A stretch of a program, with its brackets balanced. */
export interface Stretch {
  text: string
  /** Maps an offset in `text` to one in the whole source. */
  toSource: (offset: number) => number
  repairs: Repair[]
  /**
   * The source span of each outermost bracketed form, in order. One that a repair
   * closed runs one past the point where it was closed.
   */
  forms: { from: number; to: number }[]
  /** Where in the source each bracket is that a repair closed. */
  unclosed: number[]
}

/** One change to the source at `at`: text put before it, or a character blanked. */
type Edit = { at: number; insert: string } | { at: number; insert?: undefined }

/** Parses a program as the flat list of its tokens. */
export const tokenParser = parser.configure({ top: 'Tokens' })

const closerOf: Record<string, string> = { '(': ')', '[': ']', '{': '}' }

const statementStart = new RegExp(
  `^\\(\\s*(?:${statementKeywords.join('|')})(?:[\\s()\\[\\]{}"]|$)`,
  'gm',
)

const unclosedRepair = (src: string, at: number, missing: number): Repair => ({
  message:
    `This "${src[at]}" is never closed` +
    (missing === 1 ? '.' : `: ${String(missing)} closing brackets are missing.`),
  from: at,
  to: at + 1,
})

/** The start of the comment lines directly above the line at `at`, or else `at`. */
function aboveComments(src: string, at: number): number {
  let start = at
  while (start > 0) {
    const above = src.lastIndexOf('\n', start - 2) + 1
    if (!/^[ \t]*;/.test(src.slice(above, start))) break
    start = above
  }
  return start
}

/**
 * Splits `src` into stretches that can each be parsed alone, and balances the
 * brackets of each. A stretch begins at each statement keyword that starts a
 * line, with the comments above it, so a mistake in one definition is confined
 * to it.
 *
 * Missing closing brackets are added, extra ones are blanked, and an unfinished
 * string is closed at the end of its line.
 */
export function repairBrackets(src: string): Stretch[] {
  const starts = [...src.matchAll(statementStart)].map((m) =>
    aboveComments(src, m.index),
  )
  const cuts = [...new Set([0, ...starts, src.length])]
  return cuts.slice(1).map((to, i) => repairStretch(src, cuts[i], to))
}

interface Token {
  name: string
  from: number
  to: number
}

/**
 * The tokens of `src.slice(from, to)`. A string that is never closed is an
 * `Unclosed` that ends with its line.
 *
 * If the quotes do not all pair up, none of the strings is taken to span lines:
 * the one to blame would have a later string's opening quote for its own closing
 * one, and leave the last quote without a partner instead.
 */
function tokenize(src: string, from: number, to: number): Token[] {
  const tokens = tokensOf(src, from, to)
  if (!tokens.some((t) => t.name === 'Unclosed')) return tokens
  return [...src.slice(from, to).matchAll(/[^\n]+/g)].flatMap(({ index, 0: line }) => {
    const start = from + index
    const end = start + line.trimEnd().length
    const inLine = tokensOf(src, start, end)
    const lone = inLine.findIndex((t) => t.name === 'Unclosed')
    return lone < 0
      ? inLine
      : [...inLine.slice(0, lone), { ...inLine[lone], to: end }]
  })
}

/** The tokens of `src.slice(from, to)`, where a quote with no partner is an `Unclosed`. */
function tokensOf(src: string, from: number, to: number): Token[] {
  const tokens: Token[] = []
  const tree = tokenParser.parse(src.slice(from, to))
  for (let t = tree.topNode.firstChild; t !== null; t = t.nextSibling) {
    const isLoneQuote = t.type.isError && src[from + t.from] === '"'
    tokens.push({
      name: isLoneQuote ? 'Unclosed' : t.name,
      from: from + t.from,
      to: from + t.to,
    })
  }
  return tokens
}

/** Balances the brackets of `src.slice(from, to)`. */
function repairStretch(src: string, from: number, to: number): Stretch {
  const edits: Edit[] = []
  const repairs: Repair[] = []
  const forms: Stretch['forms'] = []
  const unclosed: number[] = []
  /** Where each bracket still open is, outermost first. */
  const open: number[] = []
  /** Closes every bracket from the `depth`th in, by text inserted at `at`. */
  const close = (depth: number, at: number, before = '') => {
    const closed = open.splice(depth)
    if (closed.length === 0) return
    const closers = closed.map((o) => closerOf[src[o]]).reverse()
    edits.push({ at, insert: before + closers.join('') })
    repairs.push(unclosedRepair(src, closed[0], closed.length))
    unclosed.push(...closed)
    if (depth === 0) forms.push({ from: closed[0], to: at + 1 })
  }

  for (const { name, from: at, to: end } of tokenize(src, from, to)) {
    if (name === 'Unclosed') {
      // A backslash at the end of the line would escape the quote put after it.
      const isEscaped = /[^\\](?:\\\\)*\\$/.test(src.slice(at, end))
      edits.push({ at: end, insert: isEscaped ? '\\"' : '"' })
      repairs.push({ message: 'This string is never closed.', from: at, to: at + 1 })
    } else if (name === 'Open') {
      open.push(at)
    } else if (name === 'Close') {
      const match = open.findLastIndex((o) => closerOf[src[o]] === src[at])
      if (match < 0) {
        edits.push({ at })
        repairs.push({
          message: `This "${src[at]}" does not close anything.`,
          from: at,
          to: end,
        })
        continue
      }
      close(match + 1, at)
      const [opener] = open.splice(match)
      if (match === 0) forms.push({ from: opener, to: end })
    }
  }
  // As late as possible, so that the caret stays inside the form being typed: at
  // the end of the file, or of the last line before the next stretch. The
  // brackets get a line of their own, in case that one ends in a comment.
  close(0, to === src.length ? to : to - 1, '\n')
  return { ...applyEdits(src, from, to, edits), repairs, forms, unclosed }
}

/**
 * Applies `edits`, which are in order, to `src.slice(from, to)`, and maps offsets
 * back over them.
 */
function applyEdits(
  src: string,
  from: number,
  to: number,
  edits: Edit[],
): Pick<Stretch, 'text' | 'toSource'> {
  let text = ''
  let copied = from
  /** For each insertion, where it starts and ends in `text`, and its source. */
  const inserted: { from: number; to: number; at: number }[] = []
  for (const { at, insert } of edits) {
    text += src.slice(copied, at)
    copied = at
    if (insert === undefined) {
      text += ' '
      copied = at + 1
    } else {
      inserted.push({ from: text.length, to: text.length + insert.length, at })
      text += insert
    }
  }
  text += src.slice(copied, to)
  return {
    text,
    toSource: (offset) => {
      const last = inserted.findLast((i) => i.from <= offset)
      if (last === undefined) return from + offset
      return offset < last.to ? last.at : last.at + (offset - last.to)
    },
  }
}
