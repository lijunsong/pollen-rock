import { memo, useEffect, useMemo, useRef, useState, type RefObject } from 'react';
import type { DocumentPreviewResult, Form, GivenArgument, TagDetails, Value } from '../protocol/messages';
import { DraftRunner } from '../core/draft';
import { EXAMPLE, onlyExample, withBase } from '../core/page';
import { byPath, type Listing, type ListingState } from '../core/listing';
import { joinPath, nameOf } from '../core/paths';
import type { Tag } from '../core/tags';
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
  const { isComplete, details } = useStore(workspace.library.state);
  const tag = useCurrentTag(workspace);
  const { id, version } = tag ?? {};
  useEffect(() => { if (id !== undefined) void workspace.library.ask([{ id }]); }, [workspace, id, version]);
  const known = tag && details.get(tag.id);
  return (
    <main className="tags">
      {tag && known && <TagArticle key={tag.id} tag={tag} details={known} workspace={workspace} />}
      {tag && !known && <p className="empty loading">Loading {tag.name}…</p>}
      {!tag && <p className="empty">{isComplete ? 'No page uses a tag yet.' : 'Reading the project…'}</p>}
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
      const path = tag.path ?? '';
      const group = found.get(path);
      if (group) group.push(tag);
      else found.set(path, [tag]);
    }
    const uses = (tags: readonly Tag[]) => tags.reduce((sum, tag) => sum + tag.uses, 0);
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
          const scope = tags[0] ? index.scopeOf(tags[0]).filter((directory) => directory !== '') : [];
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
                      <span className="count">{tag.uses.toLocaleString()}</span>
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

/** What to run, and the file it is from. The server shows it in a page that can use it. */
type Attempted = Pick<Form, 'source' | 'path'>;

function TagArticle({ tag, details, workspace }: { tag: Tag; details: TagDetails; workspace: Workspace }) {
  const [view, setView] = useState<View>('page');
  const { index } = useStore(workspace.library.state);
  const { name, uses } = tag;
  const { definition, forms, files } = details;
  const [first] = forms;
  const usualPath = first?.path ?? joinPath(tag.scopes[0] ?? '', 'pollen.rkt');
  const { commandChar } = index.setupFor(usualPath);
  const [attempt, setAttempt] = useState<Attempted>({ source: first?.source ?? `${commandChar}${name}{}`, path: usualPath });
  const field = useRef<HTMLTextAreaElement>(null);
  const tryThis = (chosen: Attempted) => {
    setAttempt(chosen);
    // Which may be out of sight, and is found more easily when one sees the way there
    field.current?.focus({ preventScroll: true });
    if (field.current) bringInSight(field.current, 'center');
  };
  return (
    <article className="tag">
      <header>
        <h1>{commandChar}{name}</h1>
        <p>
          {uses === 0 ? 'Not used yet' : `${count(uses, 'use')} in ${count(files, 'file')}`}
          <DefinitionLink tag={tag} definition={definition} workspace={workspace} />
        </p>
        {definition?.note != null && <p className="note">{definition.note}</p>}
      </header>

      <div className="row-head">
        <h2><label htmlFor="attempt">Try it</label></h2>
        <Choice label="How to show results" options={VIEWS} value={view} onChange={setView} />
      </div>
      <Attempt field={field} attempt={attempt} setAttempt={setAttempt} view={view} workspace={workspace} />

      {forms.length > 0 && <h2>{forms.length === 1 ? 'The way you have written it' : `The ${words(forms.length)} ways you have written it`}</h2>}
      {forms.map((form) => (
        <FormExample
          key={form.key} tag={tag} form={form} commandChar={commandChar} view={view} attempted={attempt.source} onTry={tryThis} workspace={workspace}
        />
      ))}

      <Given tag={tag} given={details.arguments} workspace={workspace} />

      {definition && (
        <>
          <h2>How it is defined</h2>
          <pre className="definition"><Source commandChar={null}>{definition.source}</Source></pre>
        </>
      )}
    </article>
  );
}

/** One way to write the tag, by an example. All other uses like it are there for those who want to see them. */
function FormExample({ tag: { id, version }, form: { key, uses, path, source }, commandChar, view, attempted, onTry, workspace }: {
  tag: Tag;
  form: Form;
  commandChar: string;
  view: View;
  /** What is in "Try it". */
  attempted: string;
  onTry: (chosen: Attempted) => void;
  workspace: Workspace;
}) {
  const [isOpen, setIsOpen] = useState(false);
  return (
    <div className="example">
      <div>
        <pre><Source commandChar={commandChar}>{source}</Source></pre>
        <p>
          {uses === 1 ? 'once' : `${uses.toLocaleString()} times`}
          <button
            type="button" className="link" title={path}
            onClick={() => void workspace.open(path, { line: 1, words: source })}
          >
            {nameOf(path)}
          </button>
          {source !== attempted && <button type="button" className="link" onClick={() => { onTry({ source, path }); }}>Try this</button>}
          {uses > 1 && (
            <button type="button" className="link" aria-expanded={isOpen} onClick={() => { setIsOpen(!isOpen); }}>
              {isOpen ? 'Show less' : `Show all ${uses.toLocaleString()}`}
            </button>
          )}
        </p>
      </div>
      <DraftResult source={source} view={view} path={path} workspace={workspace} />
      {/* After a change to the uses, the ones that we have may be wrong */}
      {isOpen && <Uses key={version} id={id} form={key} total={uses} commandChar={commandChar} attempted={attempted} onTry={onTry} workspace={workspace} />}
    </div>
  );
}

/** Where a tag was used in one form, by file. Only the sources: to run them all would take long, and "Try this" runs one. */
function Uses({ id, form, total, commandChar, attempted, onTry, workspace }: {
  id: string;
  form: string;
  total: number;
  commandChar: string;
  attempted: string;
  onTry: (chosen: Attempted) => void;
  workspace: Workspace;
}) {
  const [listing] = useState(() => workspace.library.usesOf(id, form));
  const { items } = useListing(listing);
  return (
    <div className="uses">
      {[...byPath(items)].map(([path, uses]) => (
        <section key={path} aria-label={path}>
          <h3>{path}</h3>
          <ul>
            {uses.map(({ line, source }, i) => (
              <li key={i}>
                <button type="button" className="link" onClick={() => void workspace.open(path, { line, words: source })}>line {line.toLocaleString()}</button>
                <pre><Source commandChar={commandChar}>{source}</Source></pre>
                {source !== attempted && <button type="button" className="link" onClick={() => { onTry({ source, path }); }}>Try this</button>}
              </li>
            ))}
          </ul>
        </section>
      ))}
      <More listing={listing} total={total} />
    </div>
  );
}

/** What there is of a listing. The first few come by themselves. */
function useListing<T>(listing: Listing<T>): ListingState<T> {
  useEffect(() => { void listing.more(); }, [listing]);
  return useStore(listing.state);
}

/** Gets the next few, if there are more. */
function More<T>({ listing, total }: { listing: Listing<T>; total: number }) {
  const { items, status, isWhole } = useStore(listing.state);
  if (status === 'loading') return <p className="loading" role="status">Loading…</p>;
  if (status === 'ready' && (isWhole || items.length >= total)) return null;
  return (
    <p>
      {status === 'failed' ? 'The server did not answer.' : `${items.length.toLocaleString()} of ${total.toLocaleString()}`}
      <button type="button" className="link" onClick={() => void listing.more()}>{status === 'failed' ? 'Try again' : 'Show more'}</button>
    </p>
  );
}

/** The arguments, and what each has been given. Not made again for each letter typed in "Try it". */
const Given = memo(function Given({ tag, given, workspace }: { tag: Tag; given: TagDetails['arguments']; workspace: Workspace }) {
  if (given.length === 0 || tag.uses === 0) return null;
  return (
    <>
      <h2>What it has been given</h2>
      <table>
        <tbody>{given.map((argument) => <GivenRow key={argument.name} tag={tag} argument={argument} workspace={workspace} />)}</tbody>
      </table>
    </>
  );
});

function GivenRow({ tag, argument: { name, optional, uses, distinct, values }, workspace }: {
  tag: Tag;
  argument: GivenArgument;
  workspace: Workspace;
}) {
  const [isOpen, setIsOpen] = useState(false);
  const shown = values.slice(0, 4);
  const others = distinct - shown.length;
  return (
    <tr>
      <th scope="row"><code>{name}</code></th>
      <td>{optional ? `in ${uses.toLocaleString()} of ${count(tag.uses, 'use')}` : 'always'}</td>
      <td>
        {isOpen
          ? <AllGiven key={tag.version} id={tag.id} argument={name} total={distinct} workspace={workspace} />
          : shown.map(({ source, uses: times }) => (
            <span key={source} className="value"><GivenSource source={shorten(source)} times={times} /></span>
          ))}
        {others > 0 && (
          <button type="button" className="link" aria-expanded={isOpen} onClick={() => { setIsOpen(!isOpen); }}>
            {isOpen ? 'Show less' : shown.length === 0 ? `Show ${count(others, 'value')}` : `and ${count(others, 'other')}`}
          </button>
        )}
      </td>
    </tr>
  );
}

/** Everything that an argument was given, and where. */
function AllGiven({ id, argument, total, workspace }: { id: string; argument: string; total: number; workspace: Workspace }) {
  const [listing] = useState(() => workspace.library.givenTo(id, argument));
  const { items } = useListing(listing);
  return (
    <>
      <ul aria-label={`All values of ${argument}`}>
        {items.map(({ source, truncated, uses, example: { path, line, source: words } }, i) => (
          <li key={i}>
            <span className="value"><GivenSource source={truncated ? `${source}…` : source} times={uses} /></span>
            <button type="button" className="link" title={`${path}, line ${line.toLocaleString()}`} onClick={() => void workspace.open(path, { line, words })}>
              {nameOf(path)}
            </button>
          </li>
        ))}
      </ul>
      <More listing={listing} total={total} />
    </>
  );
}

function GivenSource({ source, times }: { source: string; times: number }) {
  return (
    <>
      {source.trim() === '' ? <em>empty</em> : <code className="pr-string">{source.trim()}</code>}
      {times > 1 && ` ×${times.toLocaleString()}`}
    </>
  );
}

function words(n: number): string {
  return ['zero', 'one', 'two', 'three', 'four', 'five', 'six', 'seven', 'eight', 'nine'][n] ?? String(n);
}

function shorten(text: string): string {
  const line = text.trim().replace(/\s+/g, ' ');
  return line.length > 48 ? `${line.slice(0, 47)}…` : line;
}

function useDraft(workspace: Workspace, path: string, source: string): DocumentPreviewResult | null {
  const [runner] = useState(() => new DraftRunner(workspace.previews));
  const code = useStore(workspace.project.state).server?.code;
  useEffect(() => {
    // In the page it comes from, so that its definitions and template apply
    runner.show({ path, text: null, example: { source, at: null, inline: false } });
    runner.refresh();
  }, [runner, path, source, code]);
  useEffect(() => () => { runner.reset(); }, [runner]);
  return useStore(runner.state)?.result ?? null;
}

function Attempt({ field, attempt, setAttempt, view, workspace }: {
  field: RefObject<HTMLTextAreaElement | null>;
  attempt: Attempted;
  setAttempt: (attempt: Attempted) => void;
  view: View;
  workspace: Workspace;
}) {
  return (
    <div className="example">
      <textarea
        ref={field} id="attempt" spellCheck={false} rows={Math.min(12, Math.max(3, attempt.source.split('\n').length + 1))}
        value={attempt.source} onChange={(event) => { setAttempt({ ...attempt, source: event.target.value }); }}
      />
      <DraftResult source={attempt.source} view={view} path={attempt.path} workspace={workspace} />
    </div>
  );
}

/** What a command from the file at `path` gives. */
const DraftResult = memo(function DraftResult({ source, view, path, workspace }: {
  source: string;
  view: View;
  path: string;
  workspace: Workspace;
}) {
  const result = useDraft(workspace, path, source);
  if (!result) return <p className="result" role="status">Running…</p>;
  const { value, html, error } = result;
  if (!value || html === null) return <pre className="result problem" role="alert">{error}</pre>;
  if (view === 'html' && isNothing(value)) return <Nothing />;
  if (view !== 'page') return <pre className="result"><code>{describe(value, view)}</code></pre>;
  return <ExampleFrame html={onlyExample(withBase(html, result.path))} />;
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
