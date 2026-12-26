import { useState } from 'react';
import type { Command } from '../core/parser';
import type { Span } from '../core/positions';
import { callsOf, type Call, type Outcome, type Trace } from '../core/trace';
import { formatValue, toHtml } from '../core/values';

/** What the command at the cursor was given, and what it returned. */
export function Inspector({ commands, text, trace }: {
  commands: readonly Command[];
  text: string;
  /** Must be of this text. */
  trace: Trace | null;
}) {
  const command = commands.at(-1);
  const source = (span: Span) => text.slice(span.from, span.to);
  return (
    <section className="pane inspector-pane" aria-label="Command inspector">
      <header className="bar">
        <h2>{command ? commands.map((c) => nameOf(c, source)).join(' › ') : 'Command'}</h2>
      </header>
      {command ? (
        <CommandDetails
          key={`${String(command.from)}:${String(command.to)}`}
          command={command}
          source={source}
          trace={trace}
        />
      ) : (
        <p className="hint">Put the cursor on a command to see its arguments and result.</p>
      )}
    </section>
  );
}

function CommandDetails({ command, source, trace }: {
  command: Command;
  source: (span: Span) => string;
  trace: Trace | null;
}) {
  const [index, setIndex] = useState(0);
  const calls = trace ? callsOf(trace, command) : [];
  const call = calls[Math.min(index, calls.length - 1)];

  if (!call) {
    return (
      <div className="details">
        <Written command={command} source={source} />
        <p className="hint">{whyNoCall(trace)}</p>
      </div>
    );
  }
  return (
    <div className="details">
      {calls.length > 1 && (
        <p className="calls">
          <button disabled={index <= 0} onClick={() => { setIndex(index - 1); }} aria-label="Previous call">‹</button>
          Call {index + 1} of {calls.length}
          <button disabled={index >= calls.length - 1} onClick={() => { setIndex(index + 1); }} aria-label="Next call">›</button>
        </p>
      )}
      <Arguments call={call} />
      <Result outcome={call.outcome} />
    </div>
  );
}

function whyNoCall(trace: Trace | null): string {
  if (!trace) return 'Results appear once this is saved.';
  if (trace.status === 'running') return 'Running…';
  if (trace.truncated) return 'Not recorded: this document makes too many calls to record them all.';
  if (trace.status === 'failed') return 'The document stopped before reaching this.';
  return 'No function was called here. It may be a macro or a plain value, or it was never reached.';
}

/** The arguments as typed, for when there is no recorded call. */
function Written({ command, source }: { command: Command; source: (span: Span) => string }) {
  const { datums, body } = command;
  if (!datums && !body) return null;
  return (
    <section aria-label="Arguments as written">
      <h3>Arguments as written</h3>
      <ol>
        {datums?.map((datum) => <li key={datum.from}><code>{source(datum)}</code></li>)}
        {body && <li><code>{source(body.content)}</code></li>}
      </ol>
    </section>
  );
}

function Arguments({ call }: { call: Call }) {
  return (
    <section aria-label="Arguments">
      <h3>Arguments</h3>
      {call.args.length + call.kwargs.length === 0 && <p className="hint">None</p>}
      <ol>
        {call.args.map((value, i) => <li key={i}><code>{formatValue(value)}</code></li>)}
      </ol>
      {call.kwargs.length > 0 && (
        <dl>
          {call.kwargs.map(({ name, value }) => (
            <div key={name}>
              <dt><code>#:{name}</code></dt>
              <dd><code>{formatValue(value)}</code></dd>
            </div>
          ))}
        </dl>
      )}
    </section>
  );
}

function Result({ outcome }: { outcome: Outcome }) {
  switch (outcome.kind) {
    case 'pending':
      return <p className="hint">Has not returned yet.</p>;
    case 'raised':
      return (
        <section aria-label="Error">
          <h3>Failed</h3>
          <pre className="build-error">{outcome.message}</pre>
        </section>
      );
    case 'returned':
      return (
        <section aria-label="Returned">
          <h3>Returned</h3>
          {outcome.values.map((value, i) => {
            const html = value.kind === 'list' ? toHtml(value) : null;
            return (
              <div key={i}>
                <pre><code>{formatValue(value)}</code></pre>
                {html !== null && (
                  <>
                    <h4>As HTML</h4>
                    <pre><code>{html}</code></pre>
                  </>
                )}
              </div>
            );
          })}
        </section>
      );
    default:
      return outcome satisfies never;
  }
}

function nameOf(command: Command, source: (span: Span) => string): string {
  if (!command.head) return 'list';
  const head = source(command.head);
  return head.length > 24 ? `${head.slice(0, 23)}…` : head;
}
