import type { Workspace } from '../core/workspace';
import { CommandButton, IconButton, Menu, ModeButton } from './controls';
import { FileTree } from './FileTree';
import { Icon } from './icons';
import { TagList } from './TagsScreen';
import { useStore } from './useStore';

export function SideBar({ workspace }: { workspace: Workspace }) {
  const { screen } = useStore(workspace.state);
  const { project } = useStore(workspace.server.state);
  const name = project || 'Pollen Rock';
  return (
    <aside className="sidebar" aria-label={name}>
      <header>
        <Menu
          className="project" label={`${name}: the whole project`}
          summary={(
            <>
              <svg className="logo" viewBox="0 0 16 22" width="14" height="20" aria-hidden="true"><path d="M8 1.5 15 11 8 20.5 1 11Z" /></svg>
              <span>{name}</span>
              <Icon name="more" />
            </>
          )}
        >
          <CommandButton id="project.render" workspace={workspace} />
          <CommandButton id="server.cleanAndRestart" workspace={workspace} />
          <CommandButton id="view.server" workspace={workspace} />
        </Menu>
        <IconButton id="find" workspace={workspace} icon="find" />
        <IconButton id="entry.create" workspace={workspace} icon="newDocument" label="New" />
      </header>
      {screen === 'tags'
        ? <TagList workspace={workspace} />
        : <nav aria-label="Project files"><FileTree workspace={workspace} /></nav>}
      <footer>
        <ModeButton id="view.tags" workspace={workspace} icon="tags" isOn={screen === 'tags'} showsName />
        <IconButton id="settings" workspace={workspace} icon="settings" />
      </footer>
    </aside>
  );
}
