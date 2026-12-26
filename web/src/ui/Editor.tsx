import { useEffect, useRef } from 'react';
import type { DocumentSession } from '../core/document';
import type { Command } from '../core/parser';
import { createEditor } from './codemirror';

/** The text editor. It follows the session when the file is loaded again. */
export function Editor({ session, onCommandsAtCursor }: {
  session: DocumentSession;
  onCommandsAtCursor: (commands: readonly Command[]) => void;
}) {
  const parent = useRef<HTMLDivElement>(null);
  useEffect(() => {
    if (!parent.current) return;
    const editor = createEditor(parent.current, session, onCommandsAtCursor);
    return () => { editor.destroy(); };
  }, [session, onCommandsAtCursor]);
  return <div className="editor" ref={parent} />;
}
