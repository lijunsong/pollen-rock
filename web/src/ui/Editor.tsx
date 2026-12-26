import { useEffect, useRef } from 'react';
import type { DocumentSession } from '../core/document';
import type { Workspace } from '../core/workspace';
import { createEditor } from './codemirror';

/** The text editor. It follows the session when the file is loaded again. */
export function Editor({ session, workspace, onCard }: {
  session: DocumentSession;
  workspace: Workspace;
  onCard: (element: HTMLElement) => void;
}) {
  const parent = useRef<HTMLDivElement>(null);
  useEffect(() => {
    if (!parent.current) return;
    const editor = createEditor(parent.current, session, workspace);
    onCard(editor.card);
    return () => { editor.destroy(); };
  }, [session, workspace, onCard]);
  return <div className="editor" ref={parent} />;
}
