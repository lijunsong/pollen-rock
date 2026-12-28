import { useRef, useState } from 'react';
import { createPortal } from 'react-dom';
import type { DocumentSession, SaveState } from '../core/document';
import { shownLayout, showsSideBar, type Workspace } from '../core/workspace';
import { CommandCard } from './CommandCard';
import { CommandButton } from './controls';
import { Editor } from './Editor';
import { Logo } from './icons';
import { useSlide } from './motion';
import { PagePane } from './PagePane';
import { useStore } from './useStore';

export function WriteScreen({ workspace }: { workspace: Workspace }) {
  const state = useStore(workspace.state);
  const settings = useStore(workspace.settings);
  const { document, page, isArriving } = state;
  const layout = shownLayout(state);
  const text = useRef<HTMLElement>(null);
  useSlide(text, `${layout} ${String(showsSideBar(state, settings))}`);
  return (
    <main className="write">
      {layout !== 'page' && (
        <section className="editor-pane" aria-label="Editor" ref={text}>
          {document
            ? <DocumentEditor key={document.id} session={document} workspace={workspace} />
            : !isArriving && <div className="start"><Logo /><p>Choose a file to start writing</p></div>}
        </section>
      )}
      {page && layout !== 'text' && <PagePane key={page.id} session={page} workspace={workspace} layout={layout} />}
    </main>
  );
}

function DocumentEditor({ session, workspace }: { session: DocumentSession; workspace: Workspace }) {
  const { phase, message, path, save, selected } = useStore(session.state);
  // CodeMirror owns this element, inside the text. React fills it.
  const [card, setCard] = useState<HTMLElement | null>(null);

  if (phase === 'loading') return <p className="empty loading">Loading {path}…</p>;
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
