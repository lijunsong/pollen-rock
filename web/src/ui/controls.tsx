import type { ReactNode } from 'react';
import { getCommand, type CommandId } from '../core/commands';
import type { Definition } from '../core/tags';
import type { Workspace } from '../core/workspace';
import { piecesOf } from './source';

// CodeMirror decides by this too: both have to expect the same keys
export const isMac = /Mac|iPhone|iPad/.test(navigator.platform);

export function shortcutOf(shortcut: string): string {
  return shortcut.replace('Mod+', isMac ? '⌘' : 'Ctrl+').replace('Enter', '↵');
}

export function CommandButton({ id, workspace, label, className }: {
  id: CommandId;
  workspace: Workspace;
  label?: string;
  className?: string;
}) {
  const command = getCommand(id);
  return (
    <button
      type="button"
      className={className}
      disabled={!command.isEnabled(workspace)}
      onClick={() => command.run(workspace)}
      title={command.shortcut === undefined ? undefined : shortcutOf(command.shortcut)}
    >
      {label ?? command.title}
    </button>
  );
}

/** One of a few, all visible. */
export function Choice<T extends string>({ label, options, value, onChange }: {
  label: string;
  options: readonly { readonly value: T; readonly title: string }[];
  value: T;
  onChange: (value: T) => void;
}) {
  return (
    <div className="choice" role="group" aria-label={label}>
      {options.map((option) => (
        <button key={option.value} type="button" aria-pressed={option.value === value} onClick={() => { onChange(option.value); }}>
          {option.title}
        </button>
      ))}
    </div>
  );
}

/** Pollen markup, or Racket code if there is no command character. */
export function Source({ children, commandChar }: { children: string; commandChar: string | null }): ReactNode {
  return (
    <code className="source">
      {piecesOf(children, commandChar).map(({ text, className }, i) => <span key={i} className={className}>{text}</span>)}
    </code>
  );
}

export function DefinitionLink({ definition: { path, line, span }, workspace }: { definition: Definition; workspace: Workspace }) {
  return (
    <button type="button" className="link" onClick={() => void workspace.open(path, span)}>{path}, line {line}</button>
  );
}
