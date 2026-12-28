import { useRef } from 'react';
import { getCommand } from '../core/commands';
import type { DocumentSession } from '../core/document';
import { distinctNames } from '../core/paths';
import type { ServerState } from '../core/server';
import { shownLayout, showsSideBar, type Workspace } from '../core/workspace';
import { IconButton, ModeButton } from './controls';
import { Icon } from './icons';
import { useGlide, useMarker } from './motion';
import { useStore } from './useStore';

/** The open documents, and how to look at the one in front. */
export function TopBar({ workspace }: { workspace: Workspace }) {
  const state = useStore(workspace.state);
  const settings = useStore(workspace.settings);
  const { screen, tabs, document, page } = state;
  const layout = shownLayout(state);
  const labels = distinctNames(tabs.map(({ path }) => path));
  const isListShown = showsSideBar(state, settings) || state.peek === 'sideBar';
  const isWriting = screen === 'write';
  const bar = useRef<HTMLElement>(null);
  const names = useRef<HTMLDivElement>(null);
  // Not the tabs. When one is closed, the cross of the next has to be under the mouse at once, for the next click
  useGlide(bar, '.icon-button, .mode');
  useMarker(names);
  return (
    <header className="top" ref={bar}>
      <IconButton
        id="view.sideBar" workspace={workspace} isOn={isListShown}
        {...(screen === 'tags' ? { icon: 'tags', label: 'All tags' } : { icon: isListShown ? 'folderOpen' : 'folder' })}
      />
      <div className="tabs marked" ref={names} role="group" aria-label="Open documents">
        {tabs.map((tab, i) => (
          <Tab key={tab.id} workspace={workspace} tab={tab} label={labels[i] ?? tab.path} isCurrent={isWriting && tab === document} />
        ))}
      </div>
      <ServerStatus workspace={workspace} />
      {getCommand('view.focus').isEnabled(workspace) && (
        <IconButton id="view.focus" workspace={workspace} icon="focus" isOn={settings.focus} />
      )}
      {getCommand('view.maximize').isEnabled(workspace) && (
        <IconButton id="view.maximize" workspace={workspace} icon="maximize" isOn={settings.maximize} />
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
      {/* It stays when all is saved, to shrink to nothing */}
      <span className="unsaved" data-kind={save.kind} {...(save.kind !== 'saved' && { role: 'img', 'aria-label': 'Not saved yet' })} />
      <button type="button" className="close" aria-label={`Close ${label}`} onClick={() => void workspace.close(tab)}><Icon name="close" /></button>
    </div>
  );
}

const STATUS: Record<ServerState['status'], string> = {
  connecting: 'Connecting…',
  running: '', // which is no news
  cleaning: 'Resetting the cache…',
  restarting: 'Restarting…',
  stopped: 'Server stopped',
};

export function ServerStatus({ workspace }: { workspace: Workspace }) {
  const { status } = useStore(workspace.server.state);
  return <p className="server-status" data-status={status} role="status">{STATUS[status]}</p>;
}
