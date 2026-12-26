import { joinPath } from '../core/paths';
import type { Workspace } from '../core/workspace';
import { useStore } from './useStore';

export function FileTree({ workspace }: { workspace: Workspace }) {
  return (
    <div className="tree">
      <Directory workspace={workspace} path="" />
    </div>
  );
}

function Directory({ workspace, path }: { workspace: Workspace; path: string }) {
  const { directories, expanded, document, selected } = useStore(workspace.state);
  const entries = directories.get(path);
  if (!entries) return <p className="hint">Loading…</p>;
  if (entries.length === 0) return <p className="hint">Empty</p>;
  return (
    <ul>
      {entries.map(({ name, kind }) => {
        const child = joinPath(path, name);
        const isOpen = expanded.has(child);
        return (
          <li key={name}>
            {kind === 'directory' ? (
              <>
                <button
                  className="entry"
                  data-selected={selected?.path === child}
                  aria-expanded={isOpen}
                  onClick={() => void workspace.toggleDirectory(child)}
                >
                  <span className="twisty" aria-hidden="true">{isOpen ? '▾' : '▸'}</span>
                  {name}
                </button>
                {isOpen && <Directory workspace={workspace} path={child} />}
              </>
            ) : (
              <button
                className="entry"
                data-selected={selected?.path === child}
                aria-current={document?.path === child ? 'page' : undefined}
                onClick={() => void workspace.open(child)}
              >
                <span className="twisty" aria-hidden="true" />
                {name}
              </button>
            )}
          </li>
        );
      })}
    </ul>
  );
}
