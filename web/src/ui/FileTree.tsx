import { useState, type DragEvent } from 'react';
import { joinPath, stem, withoutOutputs } from '../core/paths';
import type { Selection, Workspace } from '../core/workspace';
import { CommandButton } from './controls';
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
  const { directories, expanded } = useStore(workspace.state);
  const entries = directories.get(path);
  if (!entries) return <p className="hint">Loading…</p>;
  if (entries.length === 0) return <p className="hint">Empty</p>;
  return (
    <ul>
      {withoutOutputs(entries).map(({ name, kind }) => {
        const child = joinPath(path, name);
        return (
          <li key={name}>
            <Row workspace={workspace} selection={{ path: child, kind }} name={name} />
            {kind === 'directory' && expanded.has(child) && <Directory workspace={workspace} path={child} />}
          </li>
        );
      })}
    </ul>
  );
}

function Row({ workspace, selection, name }: { workspace: Workspace; selection: Selection; name: string }) {
  const { path, kind } = selection;
  const { expanded, document, selected } = useStore(workspace.state);
  const isDirectory = kind === 'directory';
  const isSelected = selected?.path === path;
  const drop = useDrop(workspace, path);
  const { to } = stem(name);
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
        aria-label={name}
        aria-expanded={isDirectory ? expanded.has(path) : undefined}
        aria-current={!isDirectory && document?.path === path ? 'page' : undefined}
        onClick={() => void (isDirectory ? workspace.toggleDirectory(path) : workspace.open(path))}
      >
        {isDirectory && <span className="twisty" aria-hidden="true">{expanded.has(path) ? '▾' : '▸'}</span>}
        <span className="stem">{name.slice(0, to)}</span>
        <span className="extension">{name.slice(to)}</span>
      </button>
      {isSelected && <Menu workspace={workspace} name={name} />}
    </div>
  );
}

function Menu({ workspace, name }: { workspace: Workspace; name: string }) {
  return (
    <details
      className="menu"
      onKeyDown={(event) => { if (event.key === 'Escape') event.currentTarget.open = false; }}
      onBlur={(event) => { if (!event.currentTarget.contains(event.relatedTarget)) event.currentTarget.open = false; }}
      onClick={(event) => {
        if (event.target instanceof Element && event.target.closest('button')) event.currentTarget.open = false;
      }}
    >
      <summary aria-label={`Actions for ${name}`}>⋯</summary>
      <div>
        <CommandButton id="entry.move" workspace={workspace} />
        <CommandButton id="entry.duplicate" workspace={workspace} />
        <CommandButton id="entry.create" workspace={workspace} label="New file here" />
        <CommandButton id="entry.delete" workspace={workspace} />
      </div>
    </details>
  );
}
