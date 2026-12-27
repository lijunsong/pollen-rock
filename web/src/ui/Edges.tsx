import { useEffect, useRef, type ReactNode } from 'react';
import type { Workspace, WorkspaceState } from '../core/workspace';
import { SideBar } from './SideBar';
import { ServerStatus, TopBar } from './TopBar';

/** Around a maximized editing area: what is not shown comes when one goes to the edge of the window, and leaves with the mouse. */
export function Edges({ workspace, peek }: { workspace: Workspace; peek: WorkspaceState['peek'] }) {
  const isOpen = peek !== null;
  useEffect(() => {
    if (!isOpen) return;
    const onPointerDown = ({ target }: PointerEvent) => {
      if (target instanceof Element && !target.closest('.over, .edge, dialog')) workspace.peekAt(null);
    };
    document.addEventListener('pointerdown', onPointerDown);
    return () => { document.removeEventListener('pointerdown', onPointerDown); };
  }, [workspace, isOpen]);
  return (
    <>
      <Edge workspace={workspace} label="Show open documents" what="tabs" isShown={peek === 'tabs'}>
        <TopBar workspace={workspace} />
      </Edge>
      <Edge workspace={workspace} label="Show files" what="sideBar" isShown={peek === 'sideBar'}>
        <SideBar workspace={workspace} />
      </Edge>
      {/* The tabs have it otherwise */}
      {peek !== 'tabs' && <div className="floating"><ServerStatus workspace={workspace} /></div>}
    </>
  );
}

/** Long enough that passing by on the way out of the window does not count. In milliseconds. */
const INTENT = 90;

function Edge({ workspace, label, what, isShown, children }: {
  workspace: Workspace;
  label: string;
  what: NonNullable<WorkspaceState['peek']>;
  isShown: boolean;
  children: ReactNode;
}) {
  const timer = useRef<ReturnType<typeof setTimeout>>(undefined);
  const button = useRef<HTMLButtonElement>(null);
  useEffect(() => () => { clearTimeout(timer.current); }, []);
  return (
    <>
      <button
        ref={button} type="button" className="edge" data-side={what} aria-label={label} aria-expanded={isShown}
        onClick={() => { workspace.peekAt(what); }}
        onMouseEnter={() => { timer.current = setTimeout(() => { workspace.peekAt(what); }, INTENT); }}
        onMouseLeave={() => { clearTimeout(timer.current); }}
      />
      {isShown && (
        <div
          className="over" data-side={what}
          // Not onPointerLeave, which comes as soon as a file is dragged
          onMouseLeave={() => { workspace.peekAt(null); }}
          onKeyDown={(event) => {
            if (event.key !== 'Escape' || event.defaultPrevented) return;
            workspace.peekAt(null);
            button.current?.focus();
          }}
        >
          {children}
        </div>
      )}
    </>
  );
}
