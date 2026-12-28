import { useCallback, useEffect, useRef, useState } from 'react';
import { fileUrl, previewUrl } from '../core/api';
import { currentTrace, selectedCommand, type DocumentSession, type Preview } from '../core/document';
import { editedAmong, elementOfSpan, newElements, spanOfElement, type PageElement } from '../core/match';
import { EXAMPLE, withBase } from '../core/page';
import { nameOf } from '../core/paths';
import { lineOf } from '../core/positions';
import { commandOfSpan, reportedSpan } from '../core/trace';
import type { Layout, Workspace } from '../core/workspace';
import { CommandCard } from './CommandCard';
import { Choice, IconButton } from './controls';
import { Icon } from './icons';
import { bringInSight, move, useMarker } from './motion';
import { useStore } from './useStore';

const WIDTHS = [
  { value: 'fit', title: 'Fit the window', pixels: null },
  { value: 'phone', title: 'Phone', pixels: 390 },
  { value: 'tablet', title: 'Tablet', pixels: 820 },
  { value: 'desktop', title: 'Desktop', pixels: 1280 },
] as const;
type Width = (typeof WIDTHS)[number]['value'];

const SELECTED = 'data-pollen-rock-selected';
/** What was changed in the text last. */
const EDITED = 'data-pollen-rock-edited';

const STYLE = `
  [${SELECTED}],[${EDITED}],${EXAMPLE}{scroll-margin:80px}
  [${SELECTED}]{background-color:#FFDD77!important;color:#1F2120!important}
  ${EXAMPLE}{outline:2px dashed #C99B1E;outline-offset:4px;border-radius:4px}
  @media (prefers-reduced-motion:no-preference){[${SELECTED}]{transition:background-color .22s}}`;

/** The output of a source beside its text, or alone. Then there is room to look at a page as on other screens. */
export function PagePane({ session, workspace, layout }: {
  session: DocumentSession;
  workspace: Workspace;
  layout: Exclude<Layout, 'text'>;
}) {
  const state = useStore(session.state);
  const drafts = useStore(workspace.draft.state);
  const { document: open } = useStore(workspace.state);
  const [chosen, setChosen] = useState<Width>('fit');
  const [room, setRoom] = useState(0);
  const frame = useRef<HTMLIFrameElement>(null);
  const popover = useRef<HTMLDivElement>(null);
  const toolbar = useRef<HTMLDivElement>(null);
  const scroll = useRef(0);
  const widths = useRef<HTMLDivElement>(null);
  /** What was on the page before it was rendered again. */
  const shown = useRef<{ readonly source: string; readonly elements: readonly PageElement[] }>({ source: '', elements: [] });
  const { preview, trace, path, selected, targets, target } = state;
  const isAlone = layout === 'page';
  // Other outputs, such as LaTeX, have no elements to select and no width
  const isPage = preview?.kind === 'page';
  const width = isAlone && isPage ? chosen : 'fit';
  const draft = isPage && drafts?.draft.path === path ? drafts : null;

  const area = useCallback((element: HTMLDivElement | null) => {
    if (!element) return;
    const observer = new ResizeObserver(() => { setRoom(element.clientWidth); });
    observer.observe(element);
    return () => { observer.disconnect(); };
  }, []);

  // Show on the page what is selected in the source
  const markSelected = useCallback(() => {
    const page = frame.current?.contentDocument;
    if (!page?.body) return;
    const last = page.querySelector(`[${SELECTED}]`);
    last?.removeAttribute(SELECTED);
    const now = session.state.get();
    const current = currentTrace(now);
    const command = selectedCommand(now);
    const span = command && reportedSpan(command);
    if (!current || !span) return;
    const elements = elementsOf(page);
    const found = elements[elementOfSpan(current, elements.map(describe), span) ?? -1];
    if (!found) return;
    found.setAttribute(SELECTED, '');
    // One sees the way from the last one to this. A page that was just loaded has none.
    bringInSight(found, 'nearest', last !== null && last !== found);
  }, [session]);

  /** Puts the details of the selected command next to what it made, where there is the most room. */
  const placeDetails = useCallback(() => {
    const element = popover.current;
    const area = element?.offsetParent;
    if (!element || !area || !frame.current) return;
    const outer = area.getBoundingClientRect();
    const sheet = frame.current.getBoundingClientRect();
    const scale = sheet.width / (frame.current.offsetWidth || 1);
    const found = frame.current.contentDocument?.querySelector(`[${SELECTED}]`)?.getBoundingClientRect();
    const top = sheet.top - outer.top + (found?.top ?? 0) * scale;
    const bottom = sheet.top - outer.top + (found?.bottom ?? 0) * scale;
    const left = sheet.left - outer.left + (found?.left ?? 16) * scale;
    const isBelow = outer.height - bottom >= top;
    const room = (isBelow ? (toolbar.current?.offsetTop ?? outer.height) - bottom - GAP : top) - GAP;
    Object.assign(element.style, {
      left: `${String(Math.max(GAP, Math.min(left, outer.width - element.offsetWidth - GAP)))}px`,
      top: isBelow ? `${String(bottom + GAP)}px` : 'auto',
      bottom: isBelow ? 'auto' : `${String(outer.height - top + GAP)}px`,
      maxHeight: `${String(Math.max(160, room))}px`,
    });
  }, []);
  useEffect(markSelected, [markSelected, selected, trace, layout, width]);
  useEffect(placeDetails, [placeDetails, selected, trace, layout, width, room]);

  const onLoad = () => {
    const page = frame.current?.contentWindow;
    if (!page) return;
    addStyle(page.document);
    page.scrollTo(0, scroll.current); // stay at the same place when the page is rendered again
    page.addEventListener('scroll', () => { scroll.current = page.scrollY; placeDetails(); });
    page.document.addEventListener('click', (event) => { selectClicked(event, session); }, true);
    markSelected();
    placeDetails();
    const elements = elementsOf(page.document);
    const now = elements.map(describe);
    const fresh = innermost(newElements(shown.current.elements, now).flatMap((i) => elements[i] ?? []));
    // The page goes along with what is written, unless something on it is being looked at
    const source = session.state.get().preview?.source ?? '';
    const own = fresh[editedAmong(fresh.map(({ textContent }) => textContent), shown.current.source, source) ?? -1];
    if (own && !page.document.querySelector(`[${SELECTED}]`)) {
      own.setAttribute(EDITED, '');
      bringInSight(own, 'nearest', false); // so that what is new can be seen to appear
    }
    const changed = [...blocksOf(fresh)].filter((element) => {
      const { top, bottom } = element.getBoundingClientRect();
      return bottom > 0 && top < page.innerHeight;
    });
    for (const element of changed) move(element, [{ opacity: .35 }, { opacity: 1 }], { duration: 600, easing: 'ease-out' });
    shown.current = { source, elements: now };
  };

  useMarker(widths);

  const pixels = WIDTHS.find(({ value }) => value === width)?.pixels ?? null;
  const scale = pixels !== null && room > 0 ? Math.min(1, room / pixels) : 1;
  const size = pixels === null ? undefined : { width: pixels, height: `${String(100 / scale)}%`, transform: `scale(${String(scale)})` };
  const sheet = pixels === null ? undefined : { width: pixels * scale };
  const draftHtml = draft?.result?.html ?? null;
  // While something is being chosen, the unfinished command in the source is no news
  const problem = draft
    ? draft.result?.error ?? null
    : trace?.error?.message ?? null;
  // The text may have changed since
  const place = draft ? undefined : currentTrace(state)?.error?.spans[0];

  return (
    <section className="page-pane" aria-label="Output">
      {(session !== open || targets.length > 1) && (
        <header>
          {session !== open && <p title={path}>Output of {nameOf(path)}</p>}
          {targets.length > 1 && (
            <Choice
              label="Target" options={targets.map((value) => ({ value, title: value }))} value={target ?? targets[0] ?? ''}
              onChange={(value) => { session.setTarget(value); }}
            />
          )}
        </header>
      )}
      {problem !== null && (
        <div className="problem" role="alert">
          <pre>{problem}</pre>
          {place && (
            <button type="button" className="link" onClick={() => void workspace.open(path, { from: place.from, to: place.from })}>
              Go to line {lineOf(state.text, place.from)}
            </button>
          )}
        </div>
      )}
      <div className="page" ref={area}>
        <div className="sheet" data-width={width} style={sheet} onTransitionEnd={placeDetails}>
          {isPage && <RenderedPage key={preview.output} frame={frame} style={size} url={previewUrl(preview.output, preview.version)} onLoad={onLoad} />}
          {preview && !isPage && <OtherOutput preview={preview} />}
          {draftHtml !== null && <DraftPage html={withBase(draftHtml, path)} style={size} top={scroll} />}
        </div>
      </div>
      <p className="running" role="status">{trace?.status === 'running' && <span>Running…</span>}</p>
      {isAlone && selected !== null && (
        <div className="popover" ref={popover}>
          <CommandCard session={session} workspace={workspace} />
        </div>
      )}
      <div className="toolbar" ref={toolbar}>
        {isAlone && isPage && <div className="marked" role="group" aria-label="Width of the page" ref={widths}>
          {WIDTHS.map(({ value, title, pixels: wide }) => (
            <button
              key={value} type="button" aria-label={title} aria-pressed={value === width} data-tip={value === width ? undefined : title}
              onClick={() => { setChosen(value); }}
            >
              <Icon name={value} />
              {value === width && <span>{wide === null ? 'Fit' : `${title}, ${String(wide)}`}</span>}
            </button>
          ))}
        </div>}
        <IconButton id="document.build" workspace={workspace} icon="again" />
        {preview && (
          <a
            className="icon-button" href={fileUrl(preview.output)} target="_blank" rel="noreferrer"
            aria-label="Open in a new tab" data-tip="Open in a new tab"
          >
            <Icon name="open" />
          </a>
        )}
      </div>
    </section>
  );
}

/**
 * The page as it was last rendered. Another `src` would be one more step in the history of the
 * browser, and Back would lead through every version of the page.
 */
function RenderedPage({ frame, url, style, onLoad }: {
  frame: React.RefObject<HTMLIFrameElement | null>;
  url: string;
  style: React.CSSProperties | undefined;
  onLoad: () => void;
}) {
  const [first] = useState(url);
  const shown = useRef(url);
  useEffect(() => {
    if (shown.current === url) return;
    shown.current = url;
    frame.current?.contentWindow?.location.replace(url);
  }, [frame, url]);
  return <iframe ref={frame} title="Rendered page" style={style} src={first} onLoad={onLoad} />;
}

/** What is not a web page: shown by the browser if it can, or else as text. */
function OtherOutput({ preview: { output, kind, text, version } }: { preview: Preview }) {
  if (kind === 'browser') return <iframe key={version} title="Rendered file" src={previewUrl(output, version)} />; // see RenderedPage
  if (text !== null) return <pre tabIndex={0} aria-label="Rendered text">{text}</pre>;
  return <p className="empty">{nameOf(output)} was rendered, but cannot be shown here. <a href={fileUrl(output)} download>Download it</a></p>;
}

/** Around the details of a command, as in the style sheet. */
const GAP = 8;

/** The page with a suggestion in it, over the page as it is. */
function DraftPage({ html, style, top }: {
  html: string;
  style: React.CSSProperties | undefined;
  top: React.RefObject<number>;
}) {
  const frame = useRef<HTMLIFrameElement>(null);
  const [first] = useState(html);
  const [isReady, setIsReady] = useState(false);
  useEffect(() => {
    const page = frame.current?.contentDocument;
    if (!isReady || !page?.body) return;
    // Loading it anew for each suggestion would flicker; only the body differs
    const next = new DOMParser().parseFromString(html, 'text/html');
    page.body.replaceWith(page.adoptNode(next.body));
    page.querySelector(EXAMPLE)?.scrollIntoView({ block: 'nearest' });
  }, [html, isReady]);
  return (
    <iframe
      ref={frame}
      className="draft"
      title="Page with the suggestion"
      style={style}
      srcDoc={first}
      data-ready={isReady}
      onLoad={() => {
        const page = frame.current?.contentWindow;
        if (!page) return;
        addStyle(page.document);
        page.scrollTo(0, top.current);
        setIsReady(true);
      }}
    />
  );
}

function addStyle(page: Document): void {
  const style = page.createElement('style');
  style.textContent = STYLE;
  page.head.append(style);
}

function elementsOf(page: Document): Element[] {
  return [...page.body.querySelectorAll('*')];
}

/** Without those that others are in. */
function innermost(changed: readonly Element[]): Element[] {
  const outer = new Set<Element | null>(changed.map(({ parentElement }) => parentElement));
  return changed.filter((element) => !outer.has(element));
}

/** The paragraphs and the like that something changed in. */
function blocksOf(changed: readonly Element[]): Set<Element> {
  return new Set(changed.map((element) => {
    let block: Element = element;
    while (block.parentElement && isInline(block)) block = block.parentElement;
    return block;
  }));
}

function isInline(element: Element): boolean {
  return element.ownerDocument.defaultView?.getComputedStyle(element).display.startsWith('inline') ?? false;
}

function describe(element: Element): { tag: string; text: string } {
  return { tag: element.localName, text: element.textContent };
}

/** Clicking on something shows the command that made it. With Command or Control, links work as usual. */
function selectClicked(event: MouseEvent, session: DocumentSession): void {
  if (event.metaKey || event.ctrlKey) return;
  const trace = currentTrace(session.state.get());
  const page = event.view?.document;
  if (!trace || !page) return;
  const all = elementsOf(page);
  const described = all.map(describe);
  // The target belongs to the frame, so it is not an instance of this window's Element
  let index = all.findIndex((element) => element === event.target);
  while (index >= 0) {
    const span = spanOfElement(trace, described, index);
    if (span) {
      event.preventDefault();
      const { text, commandChar } = session.state.get();
      const command = commandOfSpan(text, commandChar, span);
      if (!command) return;
      session.select(command.from);
      const at = command.head?.to ?? command.from;
      session.goTo({ from: at, to: at });
      return;
    }
    const parent = all[index]?.parentElement;
    index = parent ? all.indexOf(parent) : -1;
  }
}
