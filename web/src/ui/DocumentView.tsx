import { useState } from 'react';
import { getCommand } from '../core/commands';
import { currentTrace, type DocumentSession, type SaveState } from '../core/document';
import type { Command } from '../core/parser';
import type { Workspace } from '../core/workspace';
import { CommandButton, Toolbar } from './App';
import { Editor } from './Editor';
import { Inspector } from './Inspector';
import { Preview } from './Preview';
import { useStore } from './useStore';

export function DocumentView({ session, workspace }: { session: DocumentSession; workspace: Workspace }) {
  const state = useStore(session.state);
  // The commands around the cursor, outermost first
  const [commands, setCommands] = useState<readonly Command[]>([]);

  if (state.phase === 'loading') return <p className="empty">Loading {state.path}…</p>;
  if (state.phase === 'failed') return <p className="empty" role="alert">{state.message}</p>;

  return (
    <div className="document" data-buildable={state.buildable}>
      <section className="pane editor-pane" aria-label="Editor">
        <header className="bar">
          <h2>{state.path}</h2>
          <SaveStatus save={state.save} />
          <Toolbar name="document" workspace={workspace} />
        </header>
        {state.save.kind === 'conflict' && (
          <div className="notice" role="alert">
            <span>Not saved: {state.save.message}.</span>
            <CommandButton command={getCommand('document.reload')} workspace={workspace} />
            <CommandButton command={getCommand('document.keepMine')} workspace={workspace} />
          </div>
        )}
        <Editor key={state.loads} session={session} onCommandsAtCursor={setCommands} />
      </section>
      {state.buildable && (
        <>
          <Preview preview={state.preview} trace={state.trace} />
          <Inspector commands={commands} text={state.text} trace={currentTrace(state)} />
        </>
      )}
    </div>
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
    <span className="status" role="status" data-kind={save.kind}>
      {SAVE_LABELS[save.kind]}
      {save.kind === 'failed' && `: ${save.message}`}
    </span>
  );
}
