import { useEffect } from 'react';
import { commandForKey, commands, getCommand, type AppCommand } from '../core/commands';
import type { Notice, Workspace } from '../core/workspace';
import { DocumentView } from './DocumentView';
import { FileTree } from './FileTree';
import { PathPrompt } from './PathPrompt';
import { useStore } from './useStore';

const isMac = /Mac|iPhone|iPad/.test(navigator.userAgent);

export function App({ workspace }: { workspace: Workspace }) {
  const { document, notice, prompt } = useStore(workspace.state);

  useEffect(() => {
    const onKeyDown = (event: KeyboardEvent) => {
      const command = commandForKey(event, isMac);
      if (!command) return;
      event.preventDefault(); // even when disabled: Mod+S must not open the browser's dialog
      event.stopPropagation();
      if (command.isEnabled(workspace)) command.run(workspace);
    };
    const onBeforeUnload = (event: BeforeUnloadEvent) => {
      const current = workspace.state.get().document;
      if (!current?.isDirty()) return;
      void current.save();
      event.preventDefault();
    };
    // Capture, so that shortcuts win over the text editor's own keys
    window.addEventListener('keydown', onKeyDown, true);
    window.addEventListener('beforeunload', onBeforeUnload);
    return () => {
      window.removeEventListener('keydown', onKeyDown, true);
      window.removeEventListener('beforeunload', onBeforeUnload);
    };
  }, [workspace]);

  return (
    <div className="app">
      <nav className="sidebar" aria-label="Project files">
        <header className="bar">
          <h1>Pollen Rock</h1>
          <CommandButton command={getCommand('project.refresh')} workspace={workspace} label="Refresh" />
        </header>
        <div className="bar tools" role="toolbar" aria-label="Files">
          <Toolbar name="files" workspace={workspace} />
        </div>
        {prompt && <PathPrompt key={`${prompt.kind} ${prompt.initial}`} prompt={prompt} workspace={workspace} />}
        <FileTree workspace={workspace} />
      </nav>
      <main className="main">
        {notice && <NoticeBar notice={notice} workspace={workspace} />}
        {document ? (
          <DocumentView key={document.id} session={document} workspace={workspace} />
        ) : (
          <p className="empty">Choose a file to start editing.</p>
        )}
      </main>
    </div>
  );
}

function NoticeBar({ notice, workspace }: { notice: Notice; workspace: Workspace }) {
  const isError = notice.kind === 'error';
  return (
    <div className="notice" data-kind={notice.kind} role={isError ? 'alert' : 'status'}>
      <span>{isError ? notice.message : `Deleted ${notice.path}`}</span>
      {!isError && <CommandButton command={getCommand('entry.restore')} workspace={workspace} />}
      <button onClick={() => { workspace.dismissNotice(); }}>Dismiss</button>
    </div>
  );
}

export function Toolbar({ name, workspace }: {
  name: NonNullable<AppCommand['toolbar']>;
  workspace: Workspace;
}) {
  return commands
    .filter((command) => command.toolbar === name)
    .map((command) => <CommandButton key={command.id} command={command} workspace={workspace} />);
}

export function CommandButton({ command, workspace, label }: {
  command: AppCommand;
  workspace: Workspace;
  label?: string;
}) {
  const shortcut = command.shortcut?.replace('Mod+', isMac ? '⌘' : 'Ctrl+').replace('Enter', '↵');
  return (
    <button
      disabled={!command.isEnabled(workspace)}
      onClick={() => command.run(workspace)}
      title={shortcut ? `${command.title} (${shortcut})` : command.title}
    >
      {label ?? command.title}
    </button>
  );
}
