import { useMemo, useState, type DragEvent } from 'react';
import { listing, type Listed, type Section } from '../core/listing';
import { isForReaders } from '../core/titles';
import type { Workspace } from '../core/workspace';
import { CommandButton, Menu } from './controls';
import { Icon } from './icons';
import { useStore } from './useStore';

const TYPE = 'application/x-pollen-rock-path';

/** What makes an element take files that are dragged onto it. */
function useDrop(workspace: Workspace, directory: string) {
  const [isOver, setIsOver] = useState(false);
  return {
    'data-over': isOver || undefined,
    onDragOver: (event: DragEvent) => {
      if (!event.dataTransfer.types.includes(TYPE)) return;
      event.preventDefault();
      event.stopPropagation();
      setIsOver(true);
    },
    onDragLeave: () => { setIsOver(false); },
    onDrop: (event: DragEvent) => {
      event.preventDefault();
      event.stopPropagation();
      setIsOver(false);
      const path = event.dataTransfer.getData(TYPE);
      if (path) void workspace.moveInto(path, directory);
    },
  };
}

export function FileTree({ workspace }: { workspace: Workspace }) {
  return (
    <div className="tree" {...useDrop(workspace, '')}>
      <Directory workspace={workspace} path="" />
    </div>
  );
}

function Directory({ workspace, path }: { workspace: Workspace; path: string }) {
  const { directories, expanded, collapsed } = useStore(workspace.state);
  const { kind, index } = useStore(workspace.library.state);
  const entries = directories.get(path);
  const listed = useMemo(() => entries && listing(path, entries, index), [path, entries, index]);
  // The titles come from the library. Without them, everything would move a moment later.
  if (!listed || kind === 'loading') return <p className="hint">Loading…</p>;
  if (entries?.length === 0) return <p className="hint">Empty</p>;
  const { pages, others } = listed;
  const list = (files: readonly Listed[]) => (
    <ul>
      {files.map((entry) => (
        <li key={entry.path}>
          <Row workspace={workspace} entry={entry} />
          {entry.kind === 'directory' && expanded.has(entry.path) && <Directory workspace={workspace} path={entry.path} />}
        </li>
      ))}
    </ul>
  );
  if (path !== '') return <>{list(pages)}{list(others)}</>;
  const section = (name: Section, title: string, files: readonly Listed[]) => files.length > 0 && (
    <section>
      <h2>
        <button type="button" aria-expanded={!collapsed.has(name)} onClick={() => { workspace.toggleSection(name); }}>
          {title}<Icon name="more" />
        </button>
      </h2>
      {!collapsed.has(name) && list(files)}
    </section>
  );
  return <>{section('pages', 'Pages', pages)}{section('others', 'Behind the pages', others)}</>;
}

function Row({ workspace, entry: { path, kind, label } }: { workspace: Workspace; entry: Listed }) {
  const { expanded, document, selected } = useStore(workspace.state);
  const isDirectory = kind === 'directory';
  const isSelected = selected?.path === path;
  const isOpen = expanded.has(path);
  const drop = useDrop(workspace, path);
  return (
    <div className="row" data-selected={isSelected} {...(isDirectory && drop)}>
      <button
        type="button"
        className="entry"
        draggable
        onDragStart={(event) => {
          event.dataTransfer.setData(TYPE, path);
          event.dataTransfer.effectAllowed = 'move';
        }}
        title={path}
        aria-label={label}
        aria-expanded={isDirectory ? isOpen : undefined}
        aria-current={!isDirectory && document?.path === path ? 'page' : undefined}
        onClick={() => void (isDirectory ? workspace.toggleDirectory(path) : workspace.open(path))}
      >
        <Icon name={isDirectory ? (isOpen ? 'folderOpen' : 'folder') : isForReaders(path) ? 'document' : 'code'} />
        <span className="stem">{label}</span>
      </button>
      {isSelected && (
        <Menu label={`Actions for ${label}`} summary="⋯">
          <CommandButton id="entry.move" workspace={workspace} />
          <CommandButton id="entry.duplicate" workspace={workspace} />
          <CommandButton id="entry.create" workspace={workspace} label="New file here" />
          <CommandButton id="entry.delete" workspace={workspace} />
        </Menu>
      )}
    </div>
  );
}
