import type { BuildErrorEvent, BuildEvent, KeywordArg, Value } from '../protocol/messages';
import type { Command } from './parser';
import { rangeToSpan, type Span } from './positions';

/** What document.build has reported so far about one saved version of a document. */
export interface Trace {
  /** The text that was run. Positions refer to it. */
  readonly text: string;
  readonly status: 'running' | 'done' | 'failed';
  readonly calls: readonly Call[];
  /** Some calls were left out because there were too many. */
  readonly truncated: boolean;
  readonly error: TraceError | null;
}

export interface Call {
  readonly name: string;
  readonly span: Span;
  readonly args: readonly Value[];
  readonly kwargs: readonly KeywordArg[];
  readonly outcome: Outcome;
}

export type Outcome =
  | { readonly kind: 'pending' }
  | { readonly kind: 'returned'; readonly values: readonly Value[] }
  | { readonly kind: 'raised'; readonly message: string };

export interface TraceError {
  readonly reason: BuildErrorEvent['reason'] | 'connection';
  readonly message: string;
  readonly spans: readonly Span[];
}

function emptyTrace(text: string): Trace {
  return {
    text,
    status: 'running',
    calls: [],
    truncated: false,
    error: null,
  };
}

/** Collects the events of one build. */
export class TraceBuilder {
  #trace: Trace;
  readonly #calls = new Map<number, Call>();
  readonly #toSpan: ReturnType<typeof rangeToSpan>;

  constructor(text: string) {
    this.#trace = emptyTrace(text);
    this.#toSpan = rangeToSpan(text);
  }

  snapshot(): Trace {
    return { ...this.#trace, calls: [...this.#calls.values()] };
  }

  add(event: BuildEvent): void {
    switch (event.type) {
      case 'started':
      case 'config':
      case 'preview':
        return; // about the document, not its calls: see DocumentSession
      case 'call': {
        const { id, name, args, kwargs, range } = event;
        this.#calls.set(id, { name, args, kwargs, span: this.#toSpan(range), outcome: { kind: 'pending' } });
        return;
      }
      case 'return':
        return this.#finish(event.id, { kind: 'returned', values: event.values });
      case 'raised':
        return this.#finish(event.id, { kind: 'raised', message: event.message });
      case 'truncated':
        return this.#set({ truncated: true });
      case 'done':
        return this.#set({ status: 'done' });
      case 'error':
        return this.fail(event.reason, event.message, event.ranges.map(this.#toSpan));
      default:
        return event satisfies never;
    }
  }

  fail(reason: TraceError['reason'], message: string, spans: readonly Span[] = []): void {
    this.#set({ status: 'failed', error: { reason, message, spans } });
  }

  #set(change: Partial<Trace>): void {
    this.#trace = { ...this.#trace, ...change };
  }

  #finish(id: number, outcome: Outcome): void {
    const call = this.#calls.get(id);
    if (call) this.#calls.set(id, { ...call, outcome });
  }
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
