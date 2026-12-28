import { memo, useEffect, useMemo, useRef, useState, type DragEvent } from 'react';
import { joinPath, nameParts } from '../core/paths';
import type { Section, Workspace } from '../core/workspace';
import type { Role } from '../protocol/messages';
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

interface Listed {
  readonly name: string;
  readonly kind: 'file' | 'directory';
}

/** Numbers in order. Kept, because making one for each comparison takes longer than all the rest. */
const byName = new Intl.Collator(undefined, { numeric: true });

/** What to list of a directory. Its order and names are those of the files, which people chose for this. */
function listing(entries: ReadonlyMap<string, Role>): Record<Section, readonly Listed[]> {
  const those = (kind: Listed['kind'], wanted: Role) => [...entries]
    .flatMap(([name, role]): Listed[] => (role === wanted ? [{ name, kind }] : []))
    .sort((a, b) => byName.compare(a.name, b.name));
  return {
    sources: [...those('directory', 'sources'), ...those('file', 'source')],
    others: [...those('directory', 'directory'), ...those('file', 'file')], // outputs are edited through their source
  };
}

export function FileTree({ workspace }: { workspace: Workspace }) {
  const tree = useRef<HTMLDivElement>(null);
  // It starts at the top each time it is shown again
  useEffect(() => { tree.current?.querySelector('[aria-current]')?.scrollIntoView({ block: 'nearest' }); }, []);
  useGlide(tree, '.row, h2, .hint:not(.loading)'); // files that were on their way are not new
  return (
    <div className="tree" ref={tree} {...useDrop(workspace, '')}>
      <Directory workspace={workspace} path="" />
    </div>
  );
}

function Directory({ workspace, path }: { workspace: Workspace; path: string }) {
  const { expanded, collapsed, document, selected } = useStore(workspace.state);
  const { directories } = useStore(workspace.project.state);
  const entries = directories.get(path);
  const listed = useMemo(() => entries && listing(entries), [entries]);
  if (!listed) return <p className="hint loading">Loading…</p>;
  if (entries?.size === 0) return <p className="hint">Empty</p>;
  const { sources, others } = listed;
  const list = (files: readonly Listed[]) => (
    <ul>
      {files.map(({ name, kind }) => {
        const itsPath = joinPath(path, name);
        const isOpen = expanded.has(itsPath);
        return (
          <li key={name}>
            <Row
              workspace={workspace} path={itsPath} name={name} kind={kind} isOpen={isOpen}
              isCurrent={document?.path === itsPath} isSelected={selected?.path === itsPath}
            />
            {kind === 'directory' && isOpen && <Directory workspace={workspace} path={itsPath} />}
          </li>
        );
      })}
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
const Row = memo(function Row({ workspace, path, name, kind, isOpen, isCurrent, isSelected }: {
  workspace: Workspace;
  path: string;
  name: string;
  kind: Listed['kind'];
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
        onClick={() => { if (isDirectory) workspace.toggleDirectory(path); else void workspace.open(path); }}
      >
        {isDirectory && <Icon name="more" />}
        <span className="stem">{stem}<span className="extension">{extension}</span></span>
      </button>
      {/* The commands are about what is selected, so there is nothing to show before */}
      <Menu label={`Actions for ${name}`} summary={<Icon name="actions" />}>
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
