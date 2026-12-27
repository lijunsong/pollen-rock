import { useEffect, useLayoutEffect, useRef, useState, type RefObject } from 'react';
import { createPortal } from 'react-dom';
import type { DocumentSession, SaveState } from '../core/document';
import { shownLayout, showsSideBar, type Workspace } from '../core/workspace';
import { CommandCard } from './CommandCard';
import { CommandButton } from './controls';
import { Editor } from './Editor';
import { Logo } from './icons';
import { PagePane } from './PagePane';
import { useStore } from './useStore';

export function WriteScreen({ workspace }: { workspace: Workspace }) {
  const state = useStore(workspace.state);
  const settings = useStore(workspace.settings);
  const { document, page } = state;
  const layout = shownLayout(state);
  const text = useRef<HTMLElement>(null);
  useSlide(text, `${layout} ${String(showsSideBar(state, settings))}`);
  return (
    <main className="write">
      {layout !== 'page' && (
        <section className="editor-pane" aria-label="Editor" ref={text}>
          {document
            ? <DocumentEditor key={document.id} session={document} workspace={workspace} />
            : <div className="start"><Logo /><p>Choose a file to start writing</p></div>}
        </section>
      )}
      {page && layout !== 'text' && <PagePane key={page.id} session={page} workspace={workspace} layout={layout} />}
    </main>
  );
}

/**
 * Lets an element glide to its new place when `key` changes, so that the eye can
 * follow the text. It is laid out once, at the end place: animating its width would
 * lay out the whole document again for each frame.
 */
function useSlide(ref: RefObject<HTMLElement | null>, key: string): void {
  const last = useRef<number | null>(null);
  useEffect(() => {
    const remember = () => { last.current = ref.current && middleOf(ref.current); };
    window.addEventListener('resize', remember);
    return () => { window.removeEventListener('resize', remember); };
  }, [ref]);
  useLayoutEffect(() => {
    const element = ref.current;
    const now = element && middleOf(element);
    if (now !== null && last.current !== null && !matchMedia('(prefers-reduced-motion: reduce)').matches) {
      element?.animate([{ transform: `translateX(${String(last.current - now)}px)` }, { transform: 'none' }], {
        duration: 320, easing: 'cubic-bezier(.3, .7, .2, 1)', // as --glide in the style sheet
      });
    }
    last.current = now;
  }, [ref, key]);
}

function middleOf(element: HTMLElement): number {
  return element.offsetLeft + element.offsetWidth / 2;
}

function DocumentEditor({ session, workspace }: { session: DocumentSession; workspace: Workspace }) {
  const { phase, message, path, save, selected } = useStore(session.state);
  // CodeMirror owns this element, inside the text. React fills it.
  const [card, setCard] = useState<HTMLElement | null>(null);

  if (phase === 'loading') return <p className="empty">Loading {path}…</p>;
  if (phase === 'failed') return <p className="empty" role="alert">{message}</p>;
  return (
    <>
      {(save.kind === 'conflict' || save.kind === 'failed') && (
        <div className="notice" role="alert">
          <span>Not saved: {save.message}.</span>
          {save.kind === 'failed' ? <CommandButton id="document.save" workspace={workspace} label="Try again" /> : (
            <>
              <CommandButton id="document.reload" workspace={workspace} />
              <CommandButton id="document.keepMine" workspace={workspace} />
            </>
          )}
        </div>
      )}
      <Editor session={session} workspace={workspace} onCard={setCard} />
      {card && selected !== null && createPortal(<CommandCard session={session} workspace={workspace} />, card)}
      {/* A dot in the tab for those who see it */}
      <p className="hidden" role="status">{SAVE_LABELS[save.kind]}</p>
    </>
  );
}

const SAVE_LABELS: Record<SaveState['kind'], string> = {
  saved: 'Saved',
  unsaved: 'Edited',
  saving: 'Saving…',
  conflict: 'Not saved',
  failed: 'Not saved',
};
