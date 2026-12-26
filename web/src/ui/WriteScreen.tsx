import { useState } from 'react';
import { createPortal } from 'react-dom';
import type { DocumentSession, SaveState } from '../core/document';
import { describeLanguage } from '../core/languages';
import { nameOf } from '../core/paths';
import type { Workspace } from '../core/workspace';
import { CommandCard } from './CommandCard';
import { CommandButton } from './controls';
import { Editor } from './Editor';
import { PagePane } from './PagePane';
import { useStore } from './useStore';

export function WriteScreen({ workspace }: { workspace: Workspace }) {
  const { tabs, document, page, layout } = useStore(workspace.state);
  // Without a page there is nothing to show but the source
  const shown = page ? layout : 'source';
  return (
    <main className="write" data-layout={shown}>
      {shown !== 'page' && (
        <section className="editor-pane" aria-label="Editor">
          <Tabs workspace={workspace} tabs={tabs} current={document} />
          {document
            ? <DocumentEditor key={document.id} session={document} workspace={workspace} />
            : <p className="empty">Choose a file to start writing.</p>}
        </section>
      )}
      {page && shown !== 'source' && <PagePane key={page.id} session={page} workspace={workspace} />}
    </main>
  );
}

function Tabs({ workspace, tabs, current }: {
  workspace: Workspace;
  tabs: readonly DocumentSession[];
  current: DocumentSession | null;
}) {
  return (
    <div className="tabs" role="group" aria-label="Open files">
      {tabs.map((tab) => <Tab key={tab.id} workspace={workspace} tab={tab} isCurrent={tab === current} />)}
    </div>
  );
}

function Tab({ workspace, tab, isCurrent }: { workspace: Workspace; tab: DocumentSession; isCurrent: boolean }) {
  const { path } = useStore(tab.state);
  const name = nameOf(path);
  return (
    <div className="tab" data-current={isCurrent}>
      <button type="button" title={path} aria-pressed={isCurrent} onClick={() => void workspace.open(path)}>{name}</button>
      <button type="button" className="close" aria-label={`Close ${name}`} onClick={() => void workspace.close(tab)}>×</button>
    </div>
  );
}

function DocumentEditor({ session, workspace }: { session: DocumentSession; workspace: Workspace }) {
  const { phase, message, path, save, selected, buildable } = useStore(session.state);
  // CodeMirror owns this element, inside the text. React fills it.
  const [card, setCard] = useState<HTMLElement | null>(null);

  if (phase === 'loading') return <p className="empty">Loading {path}…</p>;
  if (phase === 'failed') return <p className="empty" role="alert">{message}</p>;
  return (
    <>
      {save.kind === 'conflict' && (
        <div className="notice" role="alert">
          <span>Not saved: {save.message}.</span>
          <CommandButton id="document.reload" workspace={workspace} />
          <CommandButton id="document.keepMine" workspace={workspace} />
        </div>
      )}
      <Editor session={session} workspace={workspace} onCard={setCard} />
      {card && selected !== null && createPortal(<CommandCard session={session} workspace={workspace} />, card)}
      <footer className="status-line">
        <span>{describeLanguage(path)}</span>
        <SaveStatus save={save} />
        {buildable && <CommandButton id="document.build" workspace={workspace} label="Render again" />}
      </footer>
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

function SaveStatus({ save }: { save: SaveState }) {
  return (
    <span role="status" data-kind={save.kind}>
      {SAVE_LABELS[save.kind]}
      {save.kind === 'failed' && `: ${save.message}`}
    </span>
  );
}
