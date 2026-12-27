import type { Call as SentCall, FinishedBuild } from '../protocol/messages';
import type { Command } from './parser';
import { rangeToSpan, type Span } from './positions';

/** What happened when one saved version of a document ran. */
export interface Trace {
  /** The text that was run. Positions refer to it. */
  readonly text: string;
  readonly status: 'running' | 'done' | 'failed';
  readonly calls: readonly Call[];
  /** Some calls were left out because there were too many. */
  readonly truncated: boolean;
  readonly error: { readonly message: string; readonly spans: readonly Span[] } | null;
}

export interface Call extends Omit<SentCall, 'range'> {
  readonly span: Span;
}

export function runningTrace(text: string): Trace {
  return { text, status: 'running', calls: [], truncated: false, error: null };
}

export function traceOf(text: string, { calls, truncated, error }: FinishedBuild): Trace {
  const toSpan = rangeToSpan(text);
  return {
    text,
    status: error ? 'failed' : 'done',
    calls: calls.map(({ range, ...call }) => ({ ...call, span: toSpan(range) })),
    truncated,
    error: error && { message: error.message, spans: error.ranges.map(toSpan) },
  };
}

/** Racket reports ◊em{hi} as a whole, but ◊(em "hi") without the command character. */
export function reportedSpan(command: Command): Span | null {
  return command.datums || command.body ? command : command.head;
}

/**
 * The recorded calls of a command, in the order they ran. A command in a loop
 * has many; one that is a macro, a plain value, or was never reached has none.
 */
export function callsOf(trace: Trace, command: Command): Call[] {
  const span = reportedSpan(command);
  if (!span) return [];
  return trace.calls.filter((call) => call.span.from === span.from && call.span.to === span.to);
}
