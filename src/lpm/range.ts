// N.B., locations and ranges are plain data, so a compiled program holding
// them survives JSON, structuredClone and a worker message unchanged (#489).
// Their operations are the functions below rather than methods.

/** A single position within source code. */
export interface Loc {
  line: number
  col: number
  idx: number
}

/** A span of source code, from `begin` to `end`. */
export interface Range {
  begin: Loc
  end: Loc
}

export function mkLoc(line: number, col: number, idx: number): Loc {
  return { line, col, idx }
}

export function mkRange(begin: Loc, end: Loc): Range {
  return { begin, end }
}

/** @returns the range from (startLine, startCol, startIdx) to (endLine, endCol, endIdx). */
export function rangeOf(
  startLine: number,
  startCol: number,
  startIdx: number,
  endLine: number,
  endCol: number,
  endIdx: number,
): Range {
  return mkRange(mkLoc(startLine, startCol, startIdx), mkLoc(endLine, endCol, endIdx))
}

/** The range of code with no source, such as the library's generated wrappers. */
export const noRange: Range = rangeOf(-1, -1, -1, -1, -1, -1)

/** @returns whether `r` is `noRange`, tested by value since a revived one is a copy. */
export function isNoRange(r: Range): boolean {
  return r.begin.idx < 0
}

export function compareLoc(loc1: Loc, loc2: Loc): number {
  return loc1.idx - loc2.idx
}

export function rangesEqual(a: Range, b: Range): boolean {
  return a.begin.idx === b.begin.idx && a.end.idx === b.end.idx
}

/** @returns `loc` as `line:col`. */
export function locToString(loc: Loc): string {
  return `${String(loc.line)}:${String(loc.col)}`
}

/** @returns `r` as `line:col-line:col`. */
export function rangeToString(r: Range): string {
  return `${locToString(r.begin)}-${locToString(r.end)}`
}

export function rangeContains(r: Range, loc: Loc): boolean {
  return compareLoc(r.begin, loc) <= 0 && compareLoc(r.end, loc) >= 0
}

export function rangeContainsRange(r: Range, other: Range): boolean {
  return rangeContains(r, other.begin) && rangeContains(r, other.end)
}

/** @returns the last location of `r` on its first source line. */
export function firstLineEnd(r: Range, src: string): Loc {
  if (r.begin.line === r.end.line) {
    return r.end
  }

  let idx = r.begin.idx
  while (idx < r.end.idx && idx < src.length && src[idx] !== '\n') {
    idx++
  }
  const endIdx = src[idx] === '\n' ? idx - 1 : idx
  const lineStartIdx = r.begin.idx - r.begin.col + 1
  const col = endIdx - lineStartIdx + 1
  return mkLoc(r.begin.line, col, endIdx)
}

/** @returns the part of `r` on its first source line. */
export function firstLineSpan(r: Range, src: string): Range {
  return mkRange(r.begin, firstLineEnd(r, src))
}

/** @returns the smallest range covering all of `ranges`, or `noRange` if there are none. */
export function rangeUnion(...ranges: Range[]): Range {
  if (ranges.length === 0) {
    return noRange
  }
  let begin = ranges[0].begin
  let end = ranges[0].end
  for (const r of ranges) {
    if (compareLoc(r.begin, begin) < 0) {
      begin = r.begin
    }
    if (compareLoc(r.end, end) > 0) {
      end = r.end
    }
  }
  return mkRange(begin, end)
}
