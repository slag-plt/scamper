import * as L from '../lang'
import * as U from '../util'

// The steps of a trace, as sent to an output channel. A step's `output` is
// syntax rather than a value, and a step is the only thing that holds syntax:
// its own renderer draws it (src/scheme/trace.ts, src/scheme/renderers/vue.ts),
// so no renderer has to guess whether a value is syntax (#812). A student cannot
// name a struct `##...##`, so no struct of theirs is taken for a step.

/** The first step of a trace. */
export interface TraceStart extends L.Struct {
  [L.structKind]: '##trace-start##'
  output: L.Value
}

export const mkTraceStart = (output: L.Value): TraceStart =>
  U.mkStruct('##trace-start##', ['output'], [output]) as TraceStart

export const isTraceStart = (v: L.Value): v is TraceStart =>
  U.isStructKind(v, '##trace-start##')

/** A later step, which the one before it reduced to. */
export interface TraceOutput extends L.Struct {
  [L.structKind]: '##trace-output##'
  output: L.Value
}

export const mkTraceOutput = (output: L.Value): TraceOutput =>
  U.mkStruct('##trace-output##', ['output'], [output]) as TraceOutput

export const isTraceOutput = (v: L.Value): v is TraceOutput =>
  U.isStructKind(v, '##trace-output##')

/**
 * The marker a console trace puts before each reduction. The web trace has none:
 * there every step gets a container of its own (see TraceStepRenderer.vue).
 */
export const TRACE_MARKER = '--> '
