import { useEffect, useId, useRef, useState, type ReactNode } from 'react';
import { getCommand } from '../core/commands';
import { find, type Found } from '../core/find';
import { NEW_KINDS, newEntry } from '../core/newFile';
import { stem } from '../core/paths';
import { DEFAULT_SETTINGS, isLineLength, LINE_LENGTH } from '../core/settings';
import type { Dialog, Workspace } from '../core/workspace';
import { useMarker } from './motion';
import { useStore } from './useStore';

export function Dialogs({ workspace }: { workspace: Workspace }) {
  const { dialog } = useStore(workspace.state);
  switch (dialog?.kind) {
    case undefined:
      return null;
    case 'find':
      return <FindDialog workspace={workspace} />;
    case 'settings':
      return <SettingsDialog workspace={workspace} />;
    case 'new':
      return <NewDialog workspace={workspace} dialog={dialog} />;
    case 'move':
      return <MoveDialog workspace={workspace} dialog={dialog} />;
    case 'delete':
      return <DeleteDialog workspace={workspace} dialog={dialog} />;
    default:
      return dialog satisfies never;
  }
}

/** The browser keeps the focus inside, and closes it with Escape. */
function Modal({ workspace, title, className, children }: {
  workspace: Workspace;
  title: string;
  className?: string;
  children: ReactNode;
}) {
  const element = useRef<HTMLDialogElement>(null);
  useEffect(() => {
    const dialog = element.current;
    dialog?.showModal();
    dialog?.querySelector<HTMLElement>('[data-first]')?.focus();
    return () => { dialog?.close(); };
  }, []);
  return (
    <dialog
      ref={element}
      className={className}
      aria-label={title}
      onCancel={(event) => {
        event.preventDefault();
        workspace.closeDialog();
      }}
      onMouseDown={(event) => { if (event.target === event.currentTarget) workspace.closeDialog(); }}
    >
      {children}
    </dialog>
  );
}

function Buttons({ workspace, submit }: { workspace: Workspace; submit: string }) {
  return (
    <footer>
      <button type="button" onClick={() => { workspace.closeDialog(); }}>Cancel</button>
      <button type="submit" className="primary">{submit}</button>
    </footer>
  );
}

function Problem({ children }: { children: string | null }) {
  return children !== null && <p role="alert" className="problem">{children}</p>;
}

function NewDialog({ workspace, dialog }: { workspace: Workspace; dialog: Extract<Dialog, { kind: 'new' }> }) {
  const { directories } = useStore(workspace.project.state);
  const { index } = useStore(workspace.library.state);
  const others = useFound(workspace, '', 'directory');
  const [kind, setKind] = useState(NEW_KINDS[0]);
  const [directory, setDirectory] = useState(dialog.directory);
  const [name, setName] = useState('');
  if (!kind) return null;
  const known = new Set(['', dialog.directory, ...directories.keys(), ...others]);
  const project = workspace.server.state.get().project || 'Project';
  const entry = newEntry(kind, directory, name.trim() || 'name', index);
  const word = kind.id === 'folder' ? 'folder' : 'file';
  return (
    <Modal workspace={workspace} title="New file">
      <form onSubmit={(event) => {
        event.preventDefault();
        void workspace.create(newEntry(kind, directory, name.trim(), index));
      }}>
        <h2>New file</h2>
        <fieldset className="kinds">
          <legend className="hidden">What to make</legend>
          {NEW_KINDS.map((option) => (
            <label key={option.id}>
              <input type="radio" name="kind" checked={option === kind} onChange={() => { setKind(option); }} />
              <strong>{option.title}</strong>
              <span>{option.description}</span>
            </label>
          ))}
        </fieldset>
        <div className="where">
          <label>
            Folder
            <select value={directory} onChange={(event) => { setDirectory(event.target.value); }}>
              {[...known].sort().map((path) => <option key={path} value={path}>{path || project}</option>)}
            </select>
          </label>
          <label>
            Name
            <input
              data-first value={name} required spellCheck={false} autoCapitalize="off" autoComplete="off"
              onChange={(event) => { setName(event.target.value); }}
            />
          </label>
        </div>
        {name.trim() !== '' && (
          <p>Makes {entry.path}{entry.outputs.length > 0 && <>, which {kind.id === 'template' ? 'Pollen reads as' : 'renders to'} {entry.outputs.join(', ')}</>}.</p>
        )}
        <Problem>{dialog.error}</Problem>
        <Buttons workspace={workspace} submit={`Create ${word}`} />
      </form>
    </Modal>
  );
}

function MoveDialog({ workspace, dialog }: { workspace: Workspace; dialog: Extract<Dialog, { kind: 'move' }> }) {
  const input = useRef<HTMLInputElement>(null);
  useEffect(() => {
    const { from, to } = stem(dialog.path);
    input.current?.focus();
    input.current?.setSelectionRange(from, to);
  }, [dialog.path]);
  return (
    <Modal workspace={workspace} title="Rename or move">
      <form onSubmit={(event) => {
        event.preventDefault();
        void workspace.moveTo(input.current?.value.trim() ?? '');
      }}>
        <h2>Rename or move</h2>
        <label>
          New name or path
          <input ref={input} defaultValue={dialog.path} required spellCheck={false} autoCapitalize="off" autoComplete="off" />
        </label>
        {dialog.output !== null && <p>{dialog.output} was rendered from it and will be deleted.</p>}
        <Problem>{dialog.error}</Problem>
        <Buttons workspace={workspace} submit="Rename" />
      </form>
    </Modal>
  );
}

function DeleteDialog({ workspace, dialog }: { workspace: Workspace; dialog: Extract<Dialog, { kind: 'delete' }> }) {
  return (
    <Modal workspace={workspace} title="Confirm deletion">
      <form onSubmit={(event) => {
        event.preventDefault();
        void workspace.confirmDelete();
      }}>
        <h2>Delete {dialog.path}{dialog.entry === 'directory' && ' and everything in it'}?</h2>
        <p>Only what is committed to git can be recovered.</p>
        {dialog.output !== null && <p>{dialog.output} was rendered from it and will be deleted too.</p>}
        <Problem>{dialog.error}</Problem>
        <Buttons workspace={workspace} submit="Delete" />
      </form>
    </Modal>
  );
}

const SETTINGS_TABS = ['General', 'Editor', 'Interface'] as const;
type SettingsTab = (typeof SETTINGS_TABS)[number];

function SettingsDialog({ workspace }: { workspace: Workspace }) {
  const { settings } = workspace;
  const {
    deleteOutput, closeBrackets, typeWithAt, colours, focus, focusOn, maximize, maximizeTo, interfaceFont, editorFont, lineLength,
  } = useStore(settings);
  const [current, setCurrent] = useState<SettingsTab>('General');
  const tabs = useRef<HTMLDivElement>(null);
  useMarker(tabs);
  const panels: Record<SettingsTab, ReactNode> = {
    General: (
      <>
        <label className="check">
          <input type="checkbox" checked={maximize} onChange={() => { workspace.toggleMaximize(); }} />
          Maximize the editing area. Point at the top or left edge for tabs and files
        </label>
        {document.fullscreenEnabled && (
          <Select
            label="When maximized, it fills" value={maximizeTo} options={{ window: 'This window', screen: 'The whole screen' }}
            onChange={(value) => { settings.update({ maximizeTo: value }); }}
          />
        )}
        <label className="check">
          <input type="checkbox" checked={deleteOutput} onChange={({ target }) => { settings.update({ deleteOutput: target.checked }); }} />
          Renaming or deleting a source also deletes the file rendered from it
        </label>
      </>
    ),
    Editor: (
      <>
        <FontSetting
          value={editorFont} usual={DEFAULT_SETTINGS.editorFont}
          onChange={(value) => { settings.update({ editorFont: value }); }}
        />
        <LineLengthSetting value={lineLength} onChange={(value) => { settings.update({ lineLength: value }); }} />
        <label className="check">
          <input type="checkbox" checked={focus} onChange={() => { workspace.toggleFocus(); }} />
          Focus on what the cursor is in, and dim the rest
        </label>
        <Select
          label="Focus on" value={focusOn} options={{ paragraph: 'The paragraph, up to an empty line', line: 'The line, up to a line break' }}
          onChange={(value) => { settings.update({ focusOn: value }); }}
        />
        <label className="check">
          <input type="checkbox" checked={typeWithAt} onChange={({ target }) => { settings.update({ typeWithAt: target.checked }); }} />
          Typing @ writes ◊, and @@ writes @
        </label>
        <label className="check">
          <input type="checkbox" checked={closeBrackets} onChange={({ target }) => { settings.update({ closeBrackets: target.checked }); }} />
          Typing an opening brace or bracket also types the closing one
        </label>
      </>
    ),
    Interface: (
      <>
        <FontSetting
          value={interfaceFont} usual={DEFAULT_SETTINGS.interfaceFont}
          onChange={(value) => { settings.update({ interfaceFont: value }); }}
        />
        <Select
          label="Colours" value={colours} options={{ system: 'Same as this computer', light: 'Light', dark: 'Dark' }}
          onChange={(value) => { settings.update({ colours: value }); }}
        />
      </>
    ),
  };
  return (
    <Modal workspace={workspace} title="Settings">
      <form method="dialog" onSubmit={() => { workspace.closeDialog(); }}>
        <h2>Settings</h2>
        <div
          ref={tabs} className="marked" role="tablist" aria-label="Settings"
          onKeyDown={({ key, currentTarget }) => {
            const step = key === 'ArrowRight' ? 1 : key === 'ArrowLeft' ? -1 : 0;
            if (step === 0) return;
            const next = (SETTINGS_TABS.indexOf(current) + step + SETTINGS_TABS.length) % SETTINGS_TABS.length;
            currentTarget.querySelectorAll('button')[next]?.focus();
          }}
        >
          {SETTINGS_TABS.map((name) => (
            <button
              key={name} type="button" role="tab" id={`tab-${name}`} aria-controls={`panel-${name}`}
              aria-selected={name === current} tabIndex={name === current ? 0 : -1} data-first={name === current || undefined}
              onClick={() => { setCurrent(name); }} onFocus={() => { setCurrent(name); }} // Safari does not focus what is clicked
            >
              {name}
            </button>
          ))}
        </div>
        <div className="panels">
          {SETTINGS_TABS.map((name) => (
            <div key={name} role="tabpanel" id={`panel-${name}`} aria-labelledby={`tab-${name}`} data-shown={name === current}>
              {panels[name]}
            </div>
          ))}
        </div>
        <footer><button type="submit" className="primary">Done</button></footer>
      </form>
    </Modal>
  );
}

/** `options`: the name of each value. */
function Select<T extends string>({ label, value, options, onChange }: {
  label: string;
  value: T;
  options: Readonly<Record<T, string>>;
  onChange: (value: T) => void;
}) {
  const isOption = (chosen: string): chosen is T => Object.hasOwn(options, chosen);
  return (
    <label>
      {label}
      <select value={value} onChange={({ target }) => { if (isOption(target.value)) onChange(target.value); }}>
        {Object.entries<string>(options).map(([option, name]) => <option key={option} value={option}>{name}</option>)}
      </select>
    </label>
  );
}

/** A setting that is typed in, and its way back. */
function Setting<T>({ label, value, usual, onChange, children }: {
  label: string;
  value: T;
  usual: T;
  onChange: (value: T) => void;
  children: (id: string) => ReactNode;
}) {
  const id = useId();
  return (
    <div className="setting">
      <label htmlFor={id}>{label}</label>
      {value !== usual && (
        <button
          type="button" className="link" aria-label={`Reset ${label.toLowerCase()}`}
          onClick={() => {
            onChange(usual);
            document.getElementById(id)?.focus(); // this button goes away
          }}
        >
          Reset
        </button>
      )}
      {children(id)}
    </div>
  );
}

function FontSetting({ value, usual, onChange }: {
  value: string;
  usual: string;
  onChange: (value: string) => void;
}) {
  return (
    <Setting label="Font" value={value} usual={usual} onChange={onChange}>
      {(id) => (
        <>
          <input
            id={id} aria-describedby={`${id}-hint`} value={value} placeholder={usual} spellCheck={false} autoComplete="off"
            onChange={({ target }) => { onChange(target.value); }}
          />
          <p id={`${id}-hint`}>The first one that this computer has is used</p>
        </>
      )}
    </Setting>
  );
}

function LineLengthSetting({ value, onChange }: { value: number; onChange: (value: number) => void }) {
  /** What is typed, while it is: on the way to "100" there is a "10", which nobody wants to see used. */
  const [typed, setTyped] = useState<string | null>(null);
  return (
    <Setting
      label="Characters in a line" value={value} usual={DEFAULT_SETTINGS.lineLength}
      onChange={(next) => { setTyped(null); onChange(next); }}
    >
      {(id) => (
        <input
          id={id} type="number" {...LINE_LENGTH} value={typed ?? value}
          onChange={({ target }) => {
            setTyped(target.value);
            if (isLineLength(target.valueAsNumber)) onChange(target.valueAsNumber);
          }}
          onBlur={() => { setTyped(null); }}
        />
      )}
    </Setting>
  );
}

/** What the server finds. While it looks, what it found for the last query. */
function useFound(workspace: Workspace, query: string, kind: 'file' | 'directory'): readonly string[] {
  const [paths, setPaths] = useState<readonly string[]>([]);
  useEffect(() => {
    let isWanted = true;
    void workspace.api.find(query, kind).then((found) => { if (isWanted) setPaths(found); }, () => undefined);
    return () => { isWanted = false; };
  }, [workspace, query, kind]);
  return paths;
}

function FindDialog({ workspace }: { workspace: Workspace }) {
  useStore(workspace.library.state); // tags may still be loading
  useStore(workspace.project.state);
  const [query, setQuery] = useState('');
  const [chosen, setChosen] = useState(0);
  const { title } = getCommand('find');
  const found = find(workspace, query, useFound(workspace, query, 'file'));
  const current = found[Math.min(chosen, found.length - 1)];
  const run = (one: Found) => {
    workspace.closeDialog();
    void one.run();
  };
  return (
    <Modal workspace={workspace} title="Find" className="finder">
      <header>
        <input
          data-first
          role="combobox"
          aria-label={title}
          aria-expanded
          aria-controls="found"
          aria-activedescendant={current && `found ${current.id}`}
          placeholder={title}
          spellCheck={false}
          autoComplete="off"
          value={query}
          onChange={(event) => {
            setQuery(event.target.value);
            setChosen(0);
          }}
          onKeyDown={(event) => {
            const step = event.key === 'ArrowDown' ? 1 : event.key === 'ArrowUp' ? -1 : 0;
            if (step !== 0) {
              event.preventDefault();
              setChosen((chosen + step + found.length) % Math.max(1, found.length));
            } else if (event.key === 'Enter' && current) {
              event.preventDefault();
              run(current);
            }
          }}
        />
        <button type="button" onClick={() => { workspace.closeDialog(); }}>Close</button>
      </header>
      <div id="found" role="listbox" aria-label="Results">
        {found.length === 0 && <p>Nothing here is called “{query}”.</p>}
        {(['Commands', 'Files', 'Tags'] as const).map((group) => {
          const members = found.filter((one) => one.group === group);
          return members.length > 0 && (
            <div key={group} role="group" aria-label={group}>
              <h3>{group}</h3>
              {members.map((one) => (
                <div
                  key={one.id}
                  id={`found ${one.id}`}
                  role="option"
                  aria-selected={one === current}
                  ref={one === current ? (element) => { element?.scrollIntoView({ block: 'nearest' }); } : undefined}
                  onClick={() => { run(one); }}
                >
                  <strong>{one.title}</strong>
                  <span>{one.detail}</span>
                </div>
              ))}
            </div>
          );
        })}
      </div>
    </Modal>
  );
}
