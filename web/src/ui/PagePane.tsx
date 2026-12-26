import { useCallback, useEffect, useRef, useState } from 'react';
import { previewUrl } from '../core/api';
import { currentTrace, selectedCommand, type DocumentSession } from '../core/document';
import { elementOfSpan, spanOfElement } from '../core/match';
import { EXAMPLE, withBase } from '../core/page';
import { allCommands, parse } from '../core/parser';
import { nameOf } from '../core/paths';
import { reportedSpan } from '../core/trace';
import type { Workspace } from '../core/workspace';
import { CommandCard } from './CommandCard';
import { Choice } from './controls';
import { useStore } from './useStore';

const WIDTHS = [
  { value: 'fit', title: 'Fit', pixels: null },
  { value: 'phone', title: 'Phone', pixels: 390 },
  { value: 'tablet', title: 'Tablet', pixels: 820 },
  { value: 'desktop', title: 'Desktop', pixels: 1280 },
] as const;

const SELECTED = 'data-pollen-rock-selected';

const STYLE = `
  [${SELECTED}]{background-color:#FFDD77!important;color:#1D2A24!important;scroll-margin:80px}
  ${EXAMPLE}{outline:2px dashed #C99B1E;outline-offset:4px;border-radius:4px;scroll-margin:80px}`;

export function PagePane({ session, workspace }: { session: DocumentSession; workspace: Workspace }) {
  const state = useStore(session.state);
  const drafts = useStore(workspace.draft.state);
  const { layout } = useStore(workspace.state);
  const [width, setWidth] = useState<(typeof WIDTHS)[number]['value']>('fit');
  const [room, setRoom] = useState(0);
  const frame = useRef<HTMLIFrameElement>(null);
  const scroll = useRef(0);
  const { preview, trace, path, selected } = state;
  const draft = drafts?.params.path === path ? drafts : null;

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
    page.querySelectorAll(`[${SELECTED}]`).forEach((element) => { element.removeAttribute(SELECTED); });
    const now = session.state.get();
    const current = currentTrace(now);
    const command = selectedCommand(now);
    const span = command && reportedSpan(command);
    if (!current || !span) return;
    const elements = elementsOf(page);
    const found = elements[elementOfSpan(current, elements.map(describe), span) ?? -1];
    if (!found) return;
    found.setAttribute(SELECTED, '');
    found.scrollIntoView({ block: 'nearest' });
  }, [session]);
  useEffect(markSelected, [markSelected, selected, trace]);

  const onLoad = () => {
    const page = frame.current?.contentWindow;
    if (!page) return;
    addStyle(page.document);
    page.scrollTo(0, scroll.current); // stay at the same place when the page is rendered again
    page.addEventListener('scroll', () => { scroll.current = page.scrollY; });
    page.document.addEventListener('click', (event) => { selectClicked(event, session); }, true);
    markSelected();
  };

  const pixels = WIDTHS.find(({ value }) => value === width)?.pixels ?? null;
  const scale = pixels !== null && room > 0 ? Math.min(1, room / pixels) : 1;
  const size = pixels === null ? undefined : { width: pixels, height: `${String(100 / scale)}%`, transform: `scale(${String(scale)})` };
  const draftHtml = draft?.result?.html ?? null;
  // While something is being chosen, the unfinished command in the source is no news
  const problem = draft
    ? draft.result?.error ?? null
    : trace?.error?.message ?? null;

  return (
    <section className="page-pane" aria-label="Page">
      <header>
        <h2 title={preview?.output}>{preview ? nameOf(preview.output) : 'Page'}</h2>
        {trace?.status === 'running' && <span role="status">Running…</span>}
        <Choice label="Width of the page" options={WIDTHS} value={width} onChange={setWidth} />
      </header>
      {problem !== null && <pre className="problem" role="alert">{problem}</pre>}
      <div className="page" ref={area} data-width={width}>
        {preview && <iframe ref={frame} title="Rendered page" style={size} src={previewUrl(preview.output, preview.revision)} onLoad={onLoad} />}
        {draftHtml !== null && <DraftPage html={withBase(draftHtml, path)} style={size} top={scroll} />}
      </div>
      {layout === 'page' && selected !== null && <CommandCard session={session} workspace={workspace} />}
    </section>
  );
}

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
      const command = allCommands(parse(text, commandChar).nodes).find((one) => reportedSpan(one)?.from === span.from);
      if (!command) return;
      session.select(command.from);
      session.goTo({ from: command.head?.to ?? command.from, to: command.head?.to ?? command.from });
      return;
    }
    const parent = all[index]?.parentElement;
    index = parent ? all.indexOf(parent) : -1;
  }
}
