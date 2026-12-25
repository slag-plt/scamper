import type { Diagnostic } from 'vscode-languageserver-protocol'
import * as LPM from '../../../../lpm'
import { ScamperDiagnostic, isPlaceable, mkDiagnostic } from '../../../../scheme/diagnostic'
import { expandProgram } from '../../../../scheme/expansion'
import { scopeCheckProgram } from '../../../../scheme/scope'
import { parseProgramFromSource } from '../../../../scheme/lezer-bridge'
import { namedMessage } from '../../../../lpm/named-message'
import { rangeFromOffsets } from './positions'

// DiagnosticSeverity values (vscode-languageserver-protocol).
const SEVERITY_ERROR = 1
const SEVERITY_WARNING = 2

/**
 * Runs the standard analysis (parse -> expand -> scope-check) and returns the
 * results as LSP diagnostics, pushed to the editor via publishDiagnostics.
 * This is the sole diagnostics source (it replaced the CodeMirror linter). A
 * syntax error does not hide what is wrong with the rest of the program.
 * @param folder the folder that the program is in
 */
export async function computeDiagnostics(
  src: string,
  lineStarts: number[],
  folder = '',
): Promise<Diagnostic[]> {
  const diagnostics: ScamperDiagnostic[] = []
  try {
    const program = parseProgramFromSource(diagnostics, src, { folder })
    await scopeCheckProgram(diagnostics, expandProgram(program))
  } catch (e) {
    if (e instanceof LPM.ScamperError) {
      diagnostics.push(
        mkDiagnostic('Parse', 'error', e.message, e.range, e.modName),
      )
    } else {
      console.error(e)
      diagnostics.push(
        mkDiagnostic('Parse', 'error', e instanceof Error ? e.message : String(e)),
      )
    }
  }
  return diagnostics.map((d) => toLspDiagnostic(d, src, lineStarts))
}

/** An error from running `src`, at a place in it, as an LSP diagnostic. */
export function runtimeDiagnostic(
  e: LPM.ScamperError & { range: LPM.Range },
  src: string,
  lineStarts: number[],
): Diagnostic {
  return {
    range: toLspRange(e.range, src, lineStarts),
    severity: SEVERITY_ERROR,
    source: 'scamper',
    message: [namedMessage(e), e.calls].filter((s) => s !== undefined).join('\n'),
  }
}

function toLspRange(range: LPM.Range, src: string, lineStarts: number[]) {
  // +1 to cover the token's right edge (Scamper ranges are end-inclusive), but
  // an unfinished form's range already runs to the end of the document.
  const to = Math.min(range.end.idx + 1, src.length)
  return rangeFromOffsets(range.begin.idx, to, lineStarts)
}

function toLspDiagnostic(
  d: ScamperDiagnostic,
  src: string,
  lineStarts: number[],
): Diagnostic {
  // A diagnostic about another file has no place in this one -- its offsets are
  // into that file -- so it is reported at the top of the document with the
  // file named in words, rather than underlining whatever sits at those
  // coordinates here (#557). That is also what an unlocated diagnostic does.
  return {
    range: isPlaceable(d)
      ? toLspRange(d.range, src, lineStarts)
      : rangeFromOffsets(0, 0, lineStarts),
    severity: d.severity === 'error' ? SEVERITY_ERROR : SEVERITY_WARNING,
    source: 'scamper',
    message:
      d.modName === undefined ? d.message : `in ${d.modName}: ${d.message}`,
  }
}
