import { getCommand } from '../core/commands';
import type { DocumentSession } from '../core/document';
import type { ServerState } from '../core/server';
import { labelsOf } from '../core/titles';
import { shownLayout, showsSideBar, type Workspace } from '../core/workspace';
import { IconButton, ModeButton } from './controls';
import { useStore } from './useStore';

/** The open documents, and how to look at the one in front. */
export function TopBar({ workspace }: { workspace: Workspace }) {
  const state = useStore(workspace.state);
  const { screen, tabs, document, page, isPlain } = state;
  const { index } = useStore(workspace.library.state);
  const layout = shownLayout(state);
  const labels = labelsOf(tabs.map(({ path }) => path), (path) => index.titleOf(path));
  const isListShown = showsSideBar(state);
  const isWriting = screen === 'write';
  return (
    <header className="top">
      <IconButton
        id="view.sideBar" workspace={workspace} isOn={isListShown}
        {...(screen === 'tags' ? { icon: 'tags', label: 'All tags' } : { icon: isListShown ? 'folderOpen' : 'folder' })}
      />
      <div className="tabs" role="group" aria-label="Open documents">
        {tabs.map((tab, i) => (
          <Tab key={tab.id} workspace={workspace} tab={tab} label={labels[i] ?? tab.path} isCurrent={isWriting && tab === document} />
        ))}
      </div>
      <ServerStatus workspace={workspace} />
      {getCommand('view.source').isEnabled(workspace) && (
        <IconButton id="view.source" workspace={workspace} icon="code" isOn={isPlain} />
      )}
      {isWriting && page && (
        <div className="modes" role="group" aria-label="View">
          <ModeButton id="view.both" workspace={workspace} icon="both" isOn={layout === 'both'} />
          <ModeButton id="view.page" workspace={workspace} icon="page" isOn={layout === 'page'} />
        </div>
      )}
    </header>
  );
}

function Tab({ workspace, tab, label, isCurrent }: {
  workspace: Workspace;
  tab: DocumentSession;
  label: string;
  isCurrent: boolean;
}) {
  const { path, save } = useStore(tab.state);
  return (
    <div className="tab" data-current={isCurrent}>
      <button type="button" title={path} aria-pressed={isCurrent} onClick={() => void workspace.open(path)}>{label}</button>
      {save.kind !== 'saved' && <span className="unsaved" data-kind={save.kind} role="img" aria-label="Not saved yet" />}
      <button type="button" className="close" aria-label={`Close ${label}`} onClick={() => void workspace.close(tab)}>×</button>
    </div>
  );
}

const STATUS: Record<ServerState['status'], string> = {
  connecting: 'Connecting…',
  running: '', // which is no news
  cleaning: 'Cleaning…',
  restarting: 'Restarting…',
  stopped: 'Server stopped',
};

function ServerStatus({ workspace }: { workspace: Workspace }) {
  const { status } = useStore(workspace.server.state);
  return <p className="server-status" data-status={status} role="status">{STATUS[status]}</p>;
}
