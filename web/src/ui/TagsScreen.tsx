import { memo, useCallback, useEffect, useMemo, useRef, useState } from 'react';
import type { DocumentPreviewResult, TagDetails, Use, Value } from '../protocol/messages';
import { DraftRunner } from '../core/draft';
import { EXAMPLE, onlyExample, withBase } from '../core/page';
import { joinPath } from '../core/paths';
import type { Tag } from '../core/tags';
import { formatValue, toHtml } from '../core/values';
import type { Workspace } from '../core/workspace';
import { Choice, DefinitionLink, Source } from './controls';
import { Uses } from './Uses';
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

/** What is at hand. `line` is null if it is written nowhere, because the tag is not used yet. */
type Picked = Omit<Use, 'line'> & { readonly line: number | null };

function TagArticle({ tag, details, workspace }: { tag: Tag; details: TagDetails; workspace: Workspace }) {
  const { index } = useStore(workspace.library.state);
  const { name, uses } = tag;
  const { definition } = details;
  const usualPath = details.forms[0]?.path ?? joinPath(tag.scopes[0] ?? '', 'pollen.rkt');
  const { commandChar } = index.setupFor(usualPath);
  const [picked, setPicked] = useState<Use | null>(null);
  /** The first in the list, until one is picked. */
  const [first, setFirst] = useState<Use | null>(null);
  const [typed, setTyped] = useState<string | null>(null);
  const pick = useCallback((use: Use) => { setPicked(use); setTyped(null); }, []);
  const shown = picked ?? first;
  const none: Picked = { path: usualPath, line: null, source: `${commandChar}${name}{}` };
  return (
    <article className="tag">
      <header>
        <h1>{commandChar}{name}</h1>
        {definition?.note != null && <p className="note">{definition.note}</p>}
        {tag.path === null
          ? <p>No tag function. It makes an element with this name.</p>
          : <p>Defined in <DefinitionLink tag={tag} definition={definition} workspace={workspace} /></p>}
        {definition && <DefinitionSource source={definition.source} />}
      </header>
      {(shown ?? uses === 0) && (
        <Bench
          picked={shown ?? none} typed={typed} workspace={workspace}
          // From now on it is this one, also if another comes to be the first
          onType={(text) => { setPicked(shown); setTyped(text); }}
        />
      )}
      {uses === 0
        ? <h2>Not used yet</h2>
        : <Uses tag={tag} details={details} picked={shown} onPick={pick} onFirst={setFirst} workspace={workspace} />}
    </article>
  );
}

/** What fits is all there. Of more, one sees how it starts. */
const MOST_LINES = 6;

function DefinitionSource({ source }: { source: string }) {
  const [isOpen, setIsOpen] = useState(false);
  const lines = source.split('\n');
  const isLong = lines.length > MOST_LINES;
  return (
    <>
      <pre className="definition"><Source commandChar={null}>{isLong && !isOpen ? lines.slice(0, MOST_LINES - 1).join('\n') : source}</Source></pre>
      {isLong && (
        <button type="button" className="link" aria-expanded={isOpen} onClick={() => { setIsOpen(!isOpen); }}>
          {isOpen ? 'Show less' : `Show all ${lines.length.toLocaleString()} lines`}
        </button>
      )}
    </>
  );
}

/** The use at hand and what it gives. Always at the same place and of the same size, so that the list stays where it is. */
function Bench({ picked: { path, line, source }, typed, onType, workspace }: {
  picked: Picked;
  /** Null as long as nobody has changed it. */
  typed: string | null;
  onType: (text: string | null) => void;
  workspace: Workspace;
}) {
  const [view, setView] = useState<View>('page');
  const attempt = typed ?? source;
  return (
    <section className="bench" aria-label="The use you picked">
      <div>
        <header>
          <label htmlFor="attempt">Source</label>
          {line !== null && (
            <button type="button" className="link place" onClick={() => void workspace.open(path, { line, words: source })}>
              <span>{path}</span><span>, line {line.toLocaleString()}</span>
            </button>
          )}
        </header>
        <textarea id="attempt" spellCheck={false} value={attempt} onChange={(event) => { onType(event.target.value); }} />
        {attempt === source
          ? <p className="hint">Type to try a change.{line !== null && ' The file stays as it is.'}</p>
          : (
            <p>
              {line !== null && 'Changed here only. The file is as it was. '}
              <button type="button" className="link" onClick={() => { onType(null); }}>Put it back</button>
            </p>
          )}
      </div>
      <div>
        <header>
          <h2>Result</h2>
          <Choice label="How to show the result" options={VIEWS} value={view} onChange={setView} />
        </header>
        <div className="output"><DraftResult source={attempt} view={view} path={path} workspace={workspace} /></div>
      </div>
    </section>
  );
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
