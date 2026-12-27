import { memo, useEffect, useMemo, useRef, useState, type DragEvent } from 'react';
import { listing, type Listed, type Section } from '../core/listing';
import { nameParts } from '../core/paths';
import type { Workspace } from '../core/workspace';
import { CommandButton, Menu } from './controls';
import { Icon } from './icons';
import { useGlide } from './motion';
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
  const tree = useRef<HTMLDivElement>(null);
  // It starts at the top each time it is shown again
  useEffect(() => { tree.current?.querySelector('[aria-current]')?.scrollIntoView({ block: 'nearest' }); }, []);
  useGlide(tree, '.row, h2, .hint');
  return (
    <div className="tree" ref={tree} {...useDrop(workspace, '')}>
      <Directory workspace={workspace} path="" />
    </div>
  );
}

function Directory({ workspace, path }: { workspace: Workspace; path: string }) {
  const { directories, expanded, collapsed, document, selected } = useStore(workspace.state);
  const { kind, index } = useStore(workspace.library.state);
  const entries = directories.get(path);
  const listed = useMemo(() => entries && listing(path, entries, index), [path, entries, index]);
  // What is a source and what an output comes from the library. Without it, everything would move a moment later.
  if (!listed || kind === 'loading') return <p className="hint loading">Loading…</p>;
  if (entries?.length === 0) return <p className="hint">Empty</p>;
  const { sources, others } = listed;
  const list = (files: readonly Listed[]) => (
    <ul>
      {files.map((entry) => (
        <li key={entry.path}>
          <Row
            workspace={workspace} entry={entry} isOpen={expanded.has(entry.path)}
            isCurrent={document?.path === entry.path} isSelected={selected?.path === entry.path}
          />
          {entry.kind === 'directory' && expanded.has(entry.path) && <Directory workspace={workspace} path={entry.path} />}
        </li>
      ))}
    </ul>
  );
  if (path !== '') return <>{list(sources)}{list(others)}</>;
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
  return <>{section('sources', 'Source files', sources)}{section('others', 'Other files', others)}</>;
}

/** Drawn again only when something about it changes: there can be hundreds. */
const Row = memo(function Row({ workspace, entry: { path, kind, name }, isOpen, isCurrent, isSelected }: {
  workspace: Workspace;
  entry: Listed;
  isOpen: boolean;
  isCurrent: boolean;
  isSelected: boolean;
}) {
  const isDirectory = kind === 'directory';
  const drop = useDrop(workspace, path);
  const [stem, extension] = isDirectory ? [name, ''] : nameParts(name);
  return (
    // Whatever someone does here is about this entry, also when they open the menu
    <div className="row" data-selected={isSelected} onClick={() => { workspace.select({ path, kind }); }} {...(isDirectory && drop)}>
      <button
        type="button"
        className="entry"
        draggable
        onDragStart={(event) => {
          event.dataTransfer.setData(TYPE, path);
          event.dataTransfer.effectAllowed = 'move';
        }}
        title={path}
        aria-label={name}
        aria-expanded={isDirectory ? isOpen : undefined}
        aria-current={!isDirectory && isCurrent ? 'page' : undefined}
        onClick={() => void (isDirectory ? workspace.toggleDirectory(path) : workspace.open(path))}
      >
        {isDirectory && <Icon name="more" />}
        <span className="stem">{stem}<span className="extension">{extension}</span></span>
      </button>
      {/* The commands are about what is selected, so there is nothing to show before */}
      <Menu label={`Actions for ${name}`} summary="⋯">
        {isSelected && (
          <>
            <CommandButton id="entry.move" workspace={workspace} />
            <CommandButton id="entry.duplicate" workspace={workspace} />
            <CommandButton id="entry.create" workspace={workspace} label="New file here" />
            <CommandButton id="entry.delete" workspace={workspace} />
          </>
        )}
      </Menu>
    </div>
  );
});
