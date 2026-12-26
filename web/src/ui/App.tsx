import { useEffect } from 'react';
import { commandForKey, getCommand } from '../core/commands';
import type { ServerState } from '../core/server';
import type { Layout, Screen, Workspace } from '../core/workspace';
import { Choice, CommandButton, isMac, shortcutOf } from './controls';
import { Dialogs } from './Dialogs';
import { FileTree } from './FileTree';
import { ServerScreen } from './ServerScreen';
import { TagsScreen } from './TagsScreen';
import { useStore } from './useStore';
import { WriteScreen } from './WriteScreen';

export function App({ workspace }: { workspace: Workspace }) {
  const { screen, notice } = useStore(workspace.state);
  const { colours } = useStore(workspace.settings);

  useEffect(() => {
    const onKeyDown = (event: KeyboardEvent) => {
      const command = commandForKey(event, isMac);
      if (!command) return;
      event.preventDefault(); // even when disabled: Mod+S must not open the browser's dialog
      event.stopPropagation();
      if (command.isEnabled(workspace)) command.run(workspace);
    };
    const onBeforeUnload = (event: BeforeUnloadEvent) => {
      const unsaved = workspace.unsaved();
      if (unsaved.length === 0) return;
      for (const document of unsaved) void document.save();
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

  useEffect(() => {
    if (colours === 'system') delete document.documentElement.dataset['colours'];
    else document.documentElement.dataset['colours'] = colours;
  }, [colours]);

  return (
    <div className="app" data-screen={screen}>
      <Header workspace={workspace} />
      {notice !== null && (
        <div className="notice" role="alert">
          <span>{notice}</span>
          <button type="button" onClick={() => { workspace.dismissNotice(); }}>Dismiss</button>
        </div>
      )}
      <Main workspace={workspace} screen={screen} />
      <Screens workspace={workspace} narrow />
      <Dialogs workspace={workspace} />
    </div>
  );
}

function Main({ workspace, screen }: { workspace: Workspace; screen: Screen }) {
  switch (screen) {
    case 'files':
    case 'write':
      return (
        <div className="work">
          <nav className="sidebar" aria-label="Project files">
            <header>
              <h2>Files</h2>
              <CommandButton id="entry.create" workspace={workspace} label="New" className="outlined" />
            </header>
            <FileTree workspace={workspace} />
            <footer><CommandButton id="settings" workspace={workspace} /></footer>
          </nav>
          <WriteScreen workspace={workspace} />
        </div>
      );
    case 'tags':
      return <TagsScreen workspace={workspace} />;
    case 'server':
      return <ServerScreen workspace={workspace} />;
    default:
      return screen satisfies never;
  }
}

const LAYOUTS: readonly { value: Layout; title: string }[] = [
  { value: 'source', title: 'Source' },
  { value: 'both', title: 'Both' },
  { value: 'page', title: 'Page' },
];

function Header({ workspace }: { workspace: Workspace }) {
  const { screen, layout, page } = useStore(workspace.state);
  const { project } = useStore(workspace.server.state);
  const isWriting = screen === 'write' || screen === 'files';
  const find = getCommand('find');
  return (
    <header className="top">
      <h1>
        <svg viewBox="0 0 16 22" width="16" height="22" aria-hidden="true"><path d="M8 1.5 15 11 8 20.5 1 11Z" /></svg>
        {project || 'Pollen Rock'}
      </h1>
      <Screens workspace={workspace} />
      {isWriting && page && (
        <Choice label="What to show" options={LAYOUTS} value={layout} onChange={(value) => { workspace.setLayout(value); }} />
      )}
      <button type="button" className="find" onClick={() => find.run(workspace)}>
        <span>{find.title}</span>
        {find.shortcut !== undefined && <kbd>{shortcutOf(find.shortcut)}</kbd>}
      </button>
      <ServerStatus workspace={workspace} />
    </header>
  );
}

function Screens({ workspace, narrow = false }: { workspace: Workspace; narrow?: boolean }) {
  const { screen } = useStore(workspace.state);
  const screens: readonly { value: Screen; title: string }[] = [
    ...(narrow ? [{ value: 'files', title: 'Files' } as const] : []),
    { value: 'write', title: 'Write' },
    { value: 'tags', title: 'Tags' },
    { value: 'server', title: 'Server' },
  ];
  const current = !narrow && screen === 'files' ? 'write' : screen;
  return (
    <nav className={narrow ? 'screens narrow' : 'screens'} aria-label="Screens">
      {screens.map(({ value, title }) => (
        <button
          key={value}
          type="button"
          aria-current={value === current ? 'page' : undefined}
          onClick={() => { workspace.showScreen(value); }}
        >
          {title}
        </button>
      ))}
    </nav>
  );
}

const STATUS: Record<ServerState['status'], string> = {
  connecting: 'Connecting…',
  running: 'Server running',
  cleaning: 'Cleaning…',
  restarting: 'Restarting…',
  stopped: 'Server stopped',
};

function ServerStatus({ workspace }: { workspace: Workspace }) {
  const { status } = useStore(workspace.server.state);
  return <p className="server-status" data-status={status} role="status">{STATUS[status]}</p>;
}
