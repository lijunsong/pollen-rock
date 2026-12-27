import { memo, useEffect, useMemo, useRef, useState, type RefObject } from 'react';
import type { DocumentPreviewResult, Value } from '../protocol/messages';
import { DraftRunner } from '../core/draft';
import { EXAMPLE, onlyExample, withBase } from '../core/page';
import { nameOf } from '../core/paths';
import { argumentNames, valuesOf, type Tag, type TagIndex, type Use } from '../core/tags';
import { formatValue, toHtml } from '../core/values';
import { count } from '../core/words';
import type { Workspace } from '../core/workspace';
import { Choice, DefinitionLink, Source } from './controls';
import { bringInSight } from './motion';
import { useStore } from './useStore';

type View = 'page' | 'html' | 'xexpr';

const VIEWS: readonly { value: View; title: string }[] = [
  { value: 'page', title: 'On the page' },
  { value: 'html', title: 'HTML' },
  { value: 'xexpr', title: 'X-expression' },
];

function useCurrentTag(workspace: Workspace): Tag | undefined {
  const { index } = useStore(workspace.library.state);
  const { tag } = useStore(workspace.state);
  return (tag !== null && index.byId(tag)) || index.tags[0];
}

export function TagsScreen({ workspace }: { workspace: Workspace }) {
  const library = useStore(workspace.library.state);
  const tag = useCurrentTag(workspace);
  return (
    <main className="tags">
      {tag
        ? <TagDetails key={tag.id} tag={tag} index={library.index} workspace={workspace} />
        : <p className="empty">{library.kind === 'loading' ? 'Reading the project…' : library.kind === 'failed' ? library.message : 'No page uses a tag yet.'}</p>}
    </main>
  );
}

export function TagList({ workspace }: { workspace: Workspace }) {
  const { index } = useStore(workspace.library.state);
  const current = useCurrentTag(workspace);
  const [query, setQuery] = useState('');
  const groups = useMemo(() => {
    const found = new Map<string, Tag[]>();
    for (const tag of index.tags) {
      const path = tag.definition?.path ?? '';
      const group = found.get(path);
      if (group) group.push(tag);
      else found.set(path, [tag]);
    }
    const uses = (tags: readonly Tag[]) => tags.reduce((sum, tag) => sum + tag.uses.length, 0);
    return [...found].sort(([a, x], [b, y]) => Number(a === '') - Number(b === '') || uses(y) - uses(x));
  }, [index]);
  return (
    <nav aria-label="Tags">
      <input
        type="search" aria-label="Find a tag" placeholder="Find a tag" spellCheck={false}
        value={query} onChange={(event) => { setQuery(event.target.value); }}
      />
      <div className="tree">
        {groups.map(([path, tags]) => {
          const matching = tags.filter(({ name }) => name.includes(query.trim()));
          const definition = tags[0]?.definition;
          const scope = definition ? index.scopeOf(definition).filter((directory) => directory !== '') : [];
          return matching.length > 0 && (
            <section key={path}>
              <h2>{path || 'Without a tag function'}{scope.length > 0 && `, only in ${scope.join(', ')}`}</h2>
              <ul>
                {matching.map((tag) => (
                  <li key={tag.id}>
                    <button
                      type="button" className="entry" aria-current={tag === current ? 'page' : undefined}
                      onClick={() => { workspace.showTag(tag.id); }}
                    >
                      <span className="stem">{tag.name}</span>
                      <span className="count">{tag.uses.length.toLocaleString()}</span>
                    </button>
                  </li>
                ))}
              </ul>
            </section>
          );
        })}
      </div>
    </nav>
  );
}

function TagDetails({ tag, index, workspace }: { tag: Tag; index: TagIndex; workspace: Workspace }) {
  const [view, setView] = useState<View>('page');
  const { name, definition, uses, forms } = tag;
  const first = forms[0]?.example;
  const pathOf = (use: Use | undefined) => index.pageFor(tag, use?.path);
  const commandChar = index.setupFor(first?.path ?? pathOf(undefined) ?? '').commandChar;
  const [attempt, setAttempt] = useState<{ source: string; use: Use | undefined }>({
    source: first?.source ?? `${commandChar}${name}{}`, use: first,
  });
  const field = useRef<HTMLTextAreaElement>(null);
  const files = new Set(uses.map(({ path }) => path)).size;
  return (
    <article className="tag">
      <header>
        <h1>{commandChar}{name}</h1>
        <p>
          {uses.length === 0 ? 'Not used yet' : `${count(uses.length, 'use')} in ${count(files, 'file')}`}
          {definition && <DefinitionLink definition={definition} workspace={workspace} />}
        </p>
        {definition?.note != null && <p className="note">{definition.note}</p>}
      </header>

      <div className="row-head">
        <h2><label htmlFor="attempt">Try it</label></h2>
        <Choice label="How to show results" options={VIEWS} value={view} onChange={setView} />
      </div>
      <Attempt field={field} attempt={attempt} setAttempt={setAttempt} view={view} path={pathOf(attempt.use)} workspace={workspace} />

      {forms.length > 0 && <h2>{forms.length === 1 ? 'The way you have written it' : `The ${words(forms.length)} ways you have written it`}</h2>}
      {forms.map(({ key, uses: { length: times }, example }) => (
        <div className="example" key={key}>
          <div>
            <pre><Source commandChar={commandChar}>{example.source}</Source></pre>
            <p>
              {times === 1 ? 'once' : `${times.toLocaleString()} times`}
              <button
                type="button" className="link" title={example.path}
                onClick={() => void workspace.open(example.path, { from: example.from, to: example.from + example.source.length })}
              >
                {nameOf(example.path)}
              </button>
              {example.source !== attempt.source && (
                <button
                  type="button" className="link"
                  onClick={() => {
                    setAttempt({ source: example.source, use: example });
                    // Which may be out of sight, and is found more easily when one sees the way there
                    field.current?.focus({ preventScroll: true });
                    if (field.current) bringInSight(field.current, 'center');
                  }}
                >
                  Try this
                </button>
              )}
            </p>
          </div>
          <DraftResult source={example.source} view={view} path={pathOf(example)} workspace={workspace} />
        </div>
      ))}

      <Given tag={tag} />

      {definition && (
        <>
          <h2>How it is defined</h2>
          <pre className="definition"><Source commandChar={null}>{definition.source}</Source></pre>
        </>
      )}
    </article>
  );
}

/** The arguments, and what each has been given. Not made again for each letter typed in "Try it". */
const Given = memo(function Given({ tag }: { tag: Tag }) {
  const facts = argumentNames(tag);
  const total = tag.uses.length;
  if (facts.length === 0 || total === 0) return null;
  return (
    <>
      <h2>What it has been given</h2>
      <table>
        <tbody>
          {facts.map(({ name, optional, uses }) => {
            const values = valuesOf(tag, name);
            return (
              <tr key={name}>
                <th scope="row"><code>{name}</code></th>
                <td>{optional ? `in ${uses.toLocaleString()} of ${count(total, 'use')}` : 'always'}</td>
                <td>
                  {values.slice(0, 4).map(({ source, count: times }) => (
                    <span key={source} className="value">
                      {source.trim() === '' ? <em>empty</em> : <code className="pr-string">{shorten(source)}</code>}
                      {times > 1 && ` ×${times.toLocaleString()}`}
                    </span>
                  ))}
                  {values.length > 4 && `and ${count(values.length - 4, 'other')}`}
                </td>
              </tr>
            );
          })}
        </tbody>
      </table>
    </>
  );
});

function words(n: number): string {
  return ['zero', 'one', 'two', 'three', 'four', 'five', 'six', 'seven', 'eight', 'nine'][n] ?? String(n);
}

function shorten(text: string): string {
  const line = text.trim().replace(/\s+/g, ' ');
  return line.length > 48 ? `${line.slice(0, 47)}…` : line;
}

function useDraft(workspace: Workspace, path: string | undefined, source: string): DocumentPreviewResult | null {
  const [runner] = useState(() => new DraftRunner(workspace.previews));
  const { index } = useStore(workspace.library.state);
  useEffect(() => {
    if (path === undefined) return;
    // In the page it comes from, so that its definitions and template apply
    const text = workspace.library.textOf(path) ?? '';
    runner.show({ path, text, example: { source, at: null, inline: false } });
    runner.refresh(); // the index is new when a file has changed
  }, [runner, workspace, path, source, index]);
  useEffect(() => () => { runner.reset(); }, [runner]);
  return useStore(runner.state)?.result ?? null;
}

function Attempt({ field, attempt, setAttempt, view, path, workspace }: {
  field: RefObject<HTMLTextAreaElement | null>;
  attempt: { source: string; use: Use | undefined };
  setAttempt: (attempt: { source: string; use: Use | undefined }) => void;
  view: View;
  path: string | undefined;
  workspace: Workspace;
}) {
  return (
    <div className="example">
      <textarea
        ref={field} id="attempt" spellCheck={false} rows={Math.min(12, Math.max(3, attempt.source.split('\n').length + 1))}
        value={attempt.source} onChange={(event) => { setAttempt({ ...attempt, source: event.target.value }); }}
      />
      <DraftResult source={attempt.source} view={view} path={path} workspace={workspace} />
    </div>
  );
}

/** What a command gives in the page at `path`. */
const DraftResult = memo(function DraftResult({ source, view, path, workspace }: {
  source: string;
  view: View;
  path: string | undefined;
  workspace: Workspace;
}) {
  const result = useDraft(workspace, path, source);
  if (path === undefined) return <p className="result">There is no page yet that could use it.</p>;
  if (!result) return <p className="result" role="status">Running…</p>;
  const { value, html, error } = result;
  if (!value || html === null) return <pre className="result problem" role="alert">{error}</pre>;
  if (view === 'html' && isNothing(value)) return <Nothing />;
  if (view !== 'page') return <pre className="result"><code>{describe(value, view)}</code></pre>;
  return <ExampleFrame html={onlyExample(withBase(html, path))} />;
});

/** A page can take a command out of its text, such as to show it in a heading. */
function Nothing() {
  return <p className="result">Shows nothing where it is written.</p>;
}

function isNothing(value: Value): boolean {
  return value.kind === 'void' || (value.kind === 'list' && value.items.length === 0);
}

function describe(value: Value, view: 'html' | 'xexpr'): string {
  return (view === 'html' && toHtml(value)) || formatValue(value);
}

/** One example in the styles of its own page, as high as it needs to be. */
function ExampleFrame({ html }: { html: string }) {
  const frame = useRef<HTMLIFrameElement>(null);
  const [height, setHeight] = useState(48);
  const [visible, setVisible] = useState(true);
  const [isReady, setIsReady] = useState(false);
  const observer = useRef<ResizeObserver>(undefined);
  useEffect(() => () => { observer.current?.disconnect(); }, []);
  const result = (
    <iframe
      ref={frame}
      className="result"
      data-ready={isReady}
      title="Result"
      srcDoc={html}
      // Still laid out when there is nothing to see, since a script or an image may change that
      style={{ height: visible ? height : 0 }}
      onLoad={() => {
        setIsReady(true);
        const example = frame.current?.contentDocument?.querySelector(EXAMPLE);
        if (!example) return;
        // Styles hide the elements around the example, but cannot hide text
        for (let parent = example.parentElement; parent; parent = parent.parentElement) {
          for (const node of [...parent.childNodes]) if (node.nodeType === Node.TEXT_NODE) node.remove();
        }
        observer.current?.disconnect();
        const contents = example.ownerDocument.createRange();
        contents.selectNodeContents(example);
        observer.current = new ResizeObserver(() => {
          setHeight(Math.max(24, Math.ceil(example.scrollHeight)));
          setVisible(contents.getBoundingClientRect().height > 0); // not so for a <title>, or no element at all
        });
        observer.current.observe(example);
      }}
    />
  );
  return <div>{!visible && <Nothing />}{result}</div>;
}
