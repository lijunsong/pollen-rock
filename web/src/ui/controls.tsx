import { useRef, type ReactNode } from 'react';
import { getCommand, type CommandId } from '../core/commands';
import type { Tag } from '../core/tags';
import type { Definition } from '../protocol/messages';
import type { Workspace } from '../core/workspace';
import { Icon, type IconName } from './icons';
import { useMarker } from './motion';
import { piecesOf } from './source';

// CodeMirror decides by this too: both have to expect the same keys
export const isMac = /Mac|iPhone|iPad/.test(navigator.platform);

function shortcutOf(shortcut: string): string {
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

function tipOf(name: string, shortcut: string | undefined): string {
  return shortcut === undefined ? name : `${name}  ${shortcutOf(shortcut)}`;
}

/** A command as an icon. Its name and shortcut appear when it is pointed at. */
export function IconButton({ id, workspace, icon, label, isOn }: {
  id: CommandId;
  workspace: Workspace;
  icon: IconName;
  label?: string;
  /** For what stays on until it is pressed again. */
  isOn?: boolean;
}) {
  const command = getCommand(id);
  const name = label ?? command.title;
  return (
    <button
      type="button"
      className="icon-button"
      disabled={!command.isEnabled(workspace)}
      onClick={() => command.run(workspace)}
      aria-label={name}
      aria-pressed={isOn}
      data-tip={tipOf(name, command.shortcut)}
    >
      <Icon name={icon} />
    </button>
  );
}

/** An icon for a way of looking at things, if there is one. When it is on, it says so, and how to get back. */
export function ModeButton({ id, workspace, icon, isOn, showsName = false }: {
  id: CommandId;
  workspace: Workspace;
  icon: IconName;
  isOn: boolean;
  /** Also when it is off. */
  showsName?: boolean;
}) {
  const command = getCommand(id);
  const { title, shortcut } = command;
  if (!command.isEnabled(workspace)) return null;
  const tip = isOn ? getCommand('view.write').title : showsName ? undefined : title;
  return (
    <button
      type="button" className="mode" aria-label={title} aria-pressed={isOn} onClick={() => command.run(workspace)}
      data-tip={tip && tipOf(tip, shortcut)}
    >
      <Icon name={icon} />
      {(isOn || showsName) && <span>{title}</span>}
      {isOn && <Icon name="close" />}
    </button>
  );
}

/** Actions behind a button. Closes when one is chosen, and when the focus leaves it. */
export function Menu({ label, summary, className = '', children }: {
  label: string;
  summary: ReactNode;
  className?: string;
  children: ReactNode;
}) {
  return (
    <details
      className={`menu ${className}`}
      // Safari does not focus a button that is clicked. The focus goes to this instead,
      // and not out of the menu, which would close it before the click.
      tabIndex={-1}
      onKeyDown={(event) => { if (event.key === 'Escape') event.currentTarget.open = false; }}
      onBlur={(event) => { if (!event.currentTarget.contains(event.relatedTarget)) event.currentTarget.open = false; }}
      onClick={(event) => {
        if (event.target instanceof Element && event.target.closest('button')) event.currentTarget.open = false;
      }}
    >
      <summary aria-label={label}>{summary}</summary>
      <div>{children}</div>
    </details>
  );
}

/** One of a few, all visible. */
export function Choice<T extends string>({ label, options, value, onChange }: {
  label: string;
  options: readonly { readonly value: T; readonly title: string }[];
  value: T;
  onChange: (value: T) => void;
}) {
  const choices = useRef<HTMLDivElement>(null);
  useMarker(choices);
  return (
    <div className="choice marked" ref={choices} role="group" aria-label={label}>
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

/** Where a tag is defined, if it is. The line comes a moment later than the rest. */
export function DefinitionLink({ tag: { path, name }, definition, workspace }: {
  tag: Tag;
  definition: Definition | null | undefined;
  workspace: Workspace;
}) {
  if (path === null) return null;
  return <PlaceLink path={path} line={definition?.line} words={name} workspace={workspace} />;
}

export function PlaceLink({ path, line, words, workspace }: {
  path: string;
  /** If it is known. */
  line: number | undefined;
  /** What to go to in this line. */
  words: string;
  workspace: Workspace;
}) {
  return (
    <button type="button" className="link place" onClick={() => void workspace.open(path, { line: line ?? 1, words })}>
      <span>{path}</span>{line !== undefined && <span>, line {line.toLocaleString()}</span>}
    </button>
  );
}
