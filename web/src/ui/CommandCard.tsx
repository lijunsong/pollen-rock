import { useEffect, useMemo, useState } from 'react';
import { fieldsOf, setField, strayKeywords, argumentsOf, type Field } from '../core/args';
import { getCommand } from '../core/commands';
import { currentTrace, selectedCommand, type DocumentSession } from '../core/document';
import { dialectOf, isTextDialect, type TextDialect } from '../core/languages';
import { parse, type Command } from '../core/parser';
import type { Tag } from '../core/tags';
import type { Definition } from '../protocol/messages';
import { callsOf, type Call, type Trace } from '../core/trace';
import { formatValue, toHtml } from '../core/values';
import { count } from '../core/words';
import type { Workspace } from '../core/workspace';
import { CommandButton, DefinitionLink } from './controls';
import { useStore } from './useStore';

/** What one command was given, ready to change, and what it gave. */
export function CommandCard({ session, workspace }: {
  session: DocumentSession;
  workspace: Workspace;
}) {
  const state = useStore(session.state);
  const { index, details } = useStore(workspace.library.state);
  const { text, commandChar, selected, path } = state;
  const command = useMemo(
    () => selectedCommand({ text, commandChar, selected }),
    [text, commandChar, selected],
  );
  // Those inside another command give their result to that, whatever it is
  const textFrom = useMemo(
    () => {
      const dialect = dialectOf(path, text);
      return isTextDialect(dialect) && parse(text, commandChar).nodes.some(({ from }) => from === selected) ? dialect : null;
    },
    [path, text, commandChar, selected],
  );
  const head = command?.head;
  const name = head ? text.slice(head.from, head.to) : '';
  const isCode = name.startsWith('(');
  const tag = isCode ? undefined : index.lookUp(name, path);
  const id = tag?.id;
  useEffect(() => { if (id !== undefined) void workspace.library.ask([{ id }]); }, [workspace, id]);
  if (!command || !head) return null;
  const definition = tag && details.get(tag.id)?.definition;
  const params = definition?.params;
  const fields = isCode ? [] : fieldsOf(text, command, params);
  const stray = strayKeywords(argumentsOf(text, command), params ?? []);
  const trace = currentTrace(state);
  return (
    <section
      className="card"
      aria-label={isCode ? 'Racket code' : `${commandChar}${name}`}
      onKeyDown={(event) => { if (event.key === 'Escape') session.select(null); }}
    >
      <Calls trace={trace} command={command} textFrom={textFrom}>
        {(call) => fields.map((field) => (
          <FieldInput
            key={field.name}
            field={field}
            call={call}
            onChange={(value) => { session.change(setField(text, command, field, value)); }}
          />
        ))}
      </Calls>
      {stray.map((keyword) => (
        <p key={keyword} role="alert" className="problem">{name} does not take {keyword}.</p>
      ))}
      <footer>
        {getCommand('document.editSelected').isEnabled(workspace) && <CommandButton id="document.editSelected" workspace={workspace} className="primary" />}
        {tag && <TagLinks tag={tag} definition={definition} workspace={workspace} />}
        <button type="button" className="quiet" onClick={() => { session.select(null); }}>Close</button>
      </footer>
    </section>
  );
}

function TagLinks({ tag, definition, workspace }: { tag: Tag; definition: Definition | null | undefined; workspace: Workspace }) {
  return (
    <>
      <button type="button" className="link" onClick={() => { workspace.showTag(tag.id); }}>{count(tag.uses, 'use')}</button>
      <DefinitionLink tag={tag} definition={definition} workspace={workspace} />
    </>
  );
}

/** Everything about the calls of a command. One in a loop has many. */
function Calls({ trace, command, textFrom, children }: {
  trace: Trace | null;
  command: Command;
  textFrom: TextDialect | null;
  children: (call: Call | null) => React.ReactNode;
}) {
  const [chosen, setChosen] = useState(0);
  const calls = trace ? callsOf(trace, command) : [];
  const index = Math.min(chosen, Math.max(0, calls.length - 1));
  const call = calls[index] ?? null;
  return (
    <>
      <div className="fields">{children(call)}</div>
      {calls.length > 1 && (
        <p className="calls">
          Call {index + 1} of {calls.length}
          <button type="button" aria-label="Previous call" disabled={index === 0} onClick={() => { setChosen(index - 1); }}>‹</button>
          <button type="button" aria-label="Next call" disabled={index === calls.length - 1} onClick={() => { setChosen(index + 1); }}>›</button>
        </p>
      )}
      <Outcome trace={trace} call={call} textFrom={textFrom} />
    </>
  );
}

function FieldInput({ field, call, onChange }: { field: Field; call: Call | null; onChange: (value: string) => void }) {
  const { name, kind, value, position } = field;
  const isLong = value !== null && (value.includes('\n') || value.length > 60);
  const given = position === null
    ? call?.kwargs.find((argument) => `#:${argument.name}` === name)?.value
    : call?.args[position];
  const props = {
    value: value ?? '',
    placeholder: value === null ? 'left out' : '',
    spellCheck: kind === 'body',
    autoComplete: 'off',
    onChange: (event: { target: { value: string } }) => { onChange(event.target.value); },
  };
  return (
    <label>
      <span>{name}</span>
      {isLong ? <textarea rows={Math.min(6, value.split('\n').length + 1)} {...props} /> : <input {...props} />}
      {/* What code stands for is not visible in the source */}
      {kind === 'code' && given && <output>{formatValue(given)}</output>}
    </label>
  );
}

function Outcome({ trace, call, textFrom }: { trace: Trace | null; call: Call | null; textFrom: TextDialect | null }) {
  if (!trace || (trace.status === 'running' && !call)) return <p className="gives"><span>gives</span><em>Running…</em></p>;
  if (!call) {
    const why = trace.status === 'failed' ? 'Not run, because the page has a problem.'
      : trace.truncated ? 'Not recorded, because this page makes too many calls.'
      : 'No function was called here.';
    return <p className="gives"><span>gives</span><em>{why}</em></p>;
  }
  const { outcome } = call;
  switch (outcome.kind) {
    case 'pending':
      return <p className="gives"><span>gives</span><em>{trace.status === 'running' ? 'Running…' : 'It did not finish.'}</em></p>;
    case 'raised':
      return <p role="alert" className="problem">{outcome.message}</p>;
    case 'returned':
      return outcome.values.map((value, i) => {
        const isShownAsCode = textFrom !== null && value.kind === 'list';
        const why = textFrom === 'markdown'
          ? 'This shows up as code on the page, because Pollen reads the Markdown after the tags have run. Here a tag has to return Markdown or HTML, as a string.'
          : 'This shows up as code, because this kind of file is only text. Here a tag has to return a string.';
        return (
          <div key={i}>
            <p className="gives">
              <span>gives</span>
              <code>{(value.kind === 'list' && !isShownAsCode ? toHtml(value) : null) ?? formatValue(value)}</code>
            </p>
            {isShownAsCode && <p className="problem">{why}</p>}
          </div>
        );
      });
    default:
      return outcome satisfies never;
  }
}
