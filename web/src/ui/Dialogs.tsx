import { useEffect, useId, useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { getCommand } from '../core/commands';
import { find, type Found } from '../core/find';
import { NEW_KINDS, newFileForm, type NewKind } from '../core/newFile';
import { dayOf } from '../core/opening';
import { stem } from '../core/paths';
import { DEFAULT_SETTINGS, isLineLength, LINE_LENGTH } from '../core/settings';
import type { Dialog, Workspace } from '../core/workspace';
import type { DirectoryBeginningsResult } from '../protocol/messages';
import { Source } from './controls';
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

function Buttons({ workspace, submit, isPermanent = false }: { workspace: Workspace; submit: string; isPermanent?: boolean }) {
  return (
    <footer>
      <button type="button" onClick={() => { workspace.closeDialog(); }}>Cancel</button>
      <button type="submit" className={isPermanent ? 'primary permanent' : 'primary'}>{submit}</button>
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
  const [chosenKind, setKind] = useState<NewKind | null>(null);
  const [directory, setDirectory] = useState(dialog.directory);
  const [typedByUser, setTyped] = useState<string | null>(null);
  const { suggestBeginning } = useStore(workspace.settings);
  const [isWanted, setWanted] = useState(true);
  const beginnings = useBeginnings(workspace, directory);
  const { kind, typed, isWhole, namedAfter, beginning, entry } =
    newFileForm({ kind: chosenKind, directory, typed: typedByUser, isSuggested: suggestBeginning && isWanted }, beginnings, index, dayOf(new Date()));
  const input = useRef<HTMLInputElement>(null);
  const noteId = useId();
  // How the name starts is known only a moment later. What is a whole name is replaced by typing, also if someone
  // already does, so this cannot wait until it is drawn.
  useLayoutEffect(() => {
    if (typedByUser === null && document.activeElement === input.current) input.current?.setSelectionRange(isWhole ? 0 : typed.length, typed.length);
  }, [typedByUser, typed, isWhole]);
  const known = new Set(['', dialog.directory, ...directories.keys(), ...others]);
  const project = workspace.server.state.get().project || 'Project';
  const { commandChar } = index.setupFor(entry.path);
  const word = kind.id === 'folder' ? 'folder' : 'file';
  return (
    <Modal workspace={workspace} title="New file">
      <form onSubmit={(event) => {
        event.preventDefault();
        if (typed.trim() !== '') void workspace.create(entry);
      }}>
        <header>
          <h2>New file</h2>
          <label>
            Folder
            <select value={directory} onChange={(event) => { setDirectory(event.target.value); }}>
              {[...known].sort().map((path) => <option key={path} value={path}>{path || project}</option>)}
            </select>
          </label>
        </header>
        <fieldset className="kinds">
          <legend className="hidden">What to make</legend>
          {NEW_KINDS.map((option) => (
            <label key={option.id}>
              <input type="radio" name="kind" checked={option === kind} onChange={() => { setKind(option); }} />
              <strong>{option.title}{option.extension !== '' && <> <code>{option.extension}</code></>}</strong>
              <span>{option.description}</span>
            </label>
          ))}
        </fieldset>
        <div className="name">
          <label>
            Name
            <input
              ref={input} data-first value={typed} required spellCheck={false} autoCapitalize="off" autoComplete="off"
              placeholder={namedAfter === null ? undefined : `Words for ${namedAfter}, or a file name`}
              onChange={(event) => { setTyped(event.target.value); }}
            />
          </label>
          <p>Makes {entry.path}{entry.outputs.length > 0 && <>, which {kind.id === 'template' ? 'Pollen reads as' : 'renders to'} {entry.outputs.join(', ')}</>}.</p>
        </div>
        {suggestBeginning && beginning !== '' && (
          <div className="beginning">
            <label>
              <input
                type="checkbox" checked={isWanted} aria-describedby={noteId}
                onChange={(event) => { setWanted(event.target.checked); }}
              />
              Suggested beginning
            </label>
            <p id={noteId}>Optional, from the newest pages in this folder</p>
            {isWanted && <pre><Source commandChar={commandChar}>{beginning.trimEnd()}</Source></pre>}
          </div>
        )}
        <Problem>{dialog.error}</Problem>
        <Buttons workspace={workspace} submit={`Create ${word}`} />
      </form>
    </Modal>
  );
}

const NOTHING: DirectoryBeginningsResult = { files: [], names: [] };

/** How the pages in a directory begin. None until the server answers. */
function useBeginnings(workspace: Workspace, directory: string): DirectoryBeginningsResult {
  const [found, setFound] = useState({ directory, beginnings: NOTHING });
  useEffect(() => {
    let isCurrent = true;
    void workspace.api.beginnings(directory).then((beginnings) => { if (isCurrent) setFound({ directory, beginnings }); }, () => undefined);
    return () => { isCurrent = false; };
  }, [workspace, directory]);
  return found.directory === directory ? found.beginnings : NOTHING;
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
        <Buttons workspace={workspace} submit="Delete" isPermanent />
      </form>
    </Modal>
  );
}

const SETTINGS_TABS = ['General', 'Editor', 'Interface'] as const;
type SettingsTab = (typeof SETTINGS_TABS)[number];

function SettingsDialog({ workspace }: { workspace: Workspace }) {
  const { settings } = workspace;
  const {
    deleteOutput, suggestBeginning, closeBrackets, typeWithAt, colours, focus, focusOn, maximize, maximizeTo, interfaceFont, editorFont, lineLength,
  } = useStore(settings);
  const [current, setCurrent] = useState<SettingsTab>('General');
  const tabs = useRef<HTMLDivElement>(null);
  useMarker(tabs);
  const panels: Record<SettingsTab, ReactNode> = {
    General: (
      <>
        <Switch
          label="Maximize the editing area" note="Point at the top or left edge for tabs and files"
          checked={maximize} onChange={() => { workspace.toggleMaximize(); }}
        />
        {document.fullscreenEnabled && (
          <Select
            isPart label="When maximized, it fills" value={maximizeTo} options={{ window: 'This window', screen: 'The whole screen' }}
            onChange={(value) => { settings.update({ maximizeTo: value }); }}
          />
        )}
        <Switch
          label="Delete the rendered file too" note="When its source is renamed or deleted"
          checked={deleteOutput} onChange={(checked) => { settings.update({ deleteOutput: checked }); }}
        />
        <h3>New files</h3>
        <Switch
          label="Suggest a beginning" note="Like that of the newest pages in the same folder"
          checked={suggestBeginning} onChange={(checked) => { settings.update({ suggestBeginning: checked }); }}
        />
      </>
    ),
    Editor: (
      <>
        <FontSetting
          value={editorFont} usual={DEFAULT_SETTINGS.editorFont}
          onChange={(value) => { settings.update({ editorFont: value }); }}
        />
        <LineLengthSetting value={lineLength} onChange={(value) => { settings.update({ lineLength: value }); }} />
        <Switch label="Focus" note="Dims all but what the cursor is in" checked={focus} onChange={() => { workspace.toggleFocus(); }} />
        <Select
          isPart label="Focus on" value={focusOn}
          options={{ paragraph: 'The paragraph, up to an empty line', line: 'The line, up to a line break' }}
          onChange={(value) => { settings.update({ focusOn: value }); }}
        />
        <Switch
          label="Typing @ writes ◊" note="And typing @@ writes @"
          checked={typeWithAt} onChange={(checked) => { settings.update({ typeWithAt: checked }); }}
        />
        <Switch
          label="Close braces and brackets" note="Typing the opening one also types the closing one"
          checked={closeBrackets} onChange={(checked) => { settings.update({ closeBrackets: checked }); }}
        />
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

interface SettingName {
  label: string;
  note?: string;
  /** It says more about the setting above it, and is shown as one with it. */
  isPart?: boolean;
}

/** One row: what is set, and at its end the control that sets it, which gets the attributes that `children` is given. */
function Setting({ label, note, isPart = false, onReset, children }: SettingName & {
  /** Only if it is not as usual. */
  onReset?: (() => void) | undefined;
  children: (attributes: { id: string; 'aria-describedby': string | undefined }) => ReactNode;
}) {
  const id = useId();
  const noteId = `${id}-note`;
  return (
    <div className="setting" data-part={isPart || undefined}>
      <label htmlFor={id}>{label}</label>
      {onReset && (
        <button
          type="button" className="link" aria-label={`Reset ${label.toLowerCase()}`}
          onClick={() => {
            onReset();
            document.getElementById(id)?.focus(); // this button goes away
          }}
        >
          Reset
        </button>
      )}
      {children({ id, 'aria-describedby': note === undefined ? undefined : noteId })}
      {note !== undefined && <p id={noteId}>{note}</p>}
    </div>
  );
}

function Switch({ checked, onChange, ...name }: SettingName & { checked: boolean; onChange: (checked: boolean) => void }) {
  return (
    <Setting {...name}>
      {(attributes) => <input {...attributes} type="checkbox" checked={checked} onChange={({ target }) => { onChange(target.checked); }} />}
    </Setting>
  );
}

/** `options`: the name of each value. */
function Select<T extends string>({ value, options, onChange, ...name }: SettingName & {
  value: T;
  options: Readonly<Record<T, string>>;
  onChange: (value: T) => void;
}) {
  const isOption = (chosen: string): chosen is T => Object.hasOwn(options, chosen);
  return (
    <Setting {...name}>
      {(attributes) => (
        <select {...attributes} value={value} onChange={({ target }) => { if (isOption(target.value)) onChange(target.value); }}>
          {Object.entries<string>(options).map(([option, text]) => <option key={option} value={option}>{text}</option>)}
        </select>
      )}
    </Setting>
  );
}

function FontSetting({ value, usual, onChange }: {
  value: string;
  usual: string;
  onChange: (value: string) => void;
}) {
  return (
    <Setting label="Font" note="The first one you have is used" onReset={value === usual ? undefined : () => { onChange(usual); }}>
      {(attributes) => (
        <input
          {...attributes} value={value} placeholder={usual} spellCheck={false} autoComplete="off"
          onChange={({ target }) => { onChange(target.value); }}
        />
      )}
    </Setting>
  );
}

function LineLengthSetting({ value, onChange }: { value: number; onChange: (value: number) => void }) {
  /** What is typed, while it is: on the way to "100" there is a "10", which nobody wants to see used. */
  const [typed, setTyped] = useState<string | null>(null);
  return (
    <Setting
      label="Characters in a line"
      onReset={value === DEFAULT_SETTINGS.lineLength ? undefined : () => { setTyped(null); onChange(DEFAULT_SETTINGS.lineLength); }}
    >
      {(attributes) => (
        <input
          {...attributes} type="number" {...LINE_LENGTH} value={typed ?? value}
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
                  <span className="title">{one.title}</span>
                  <span className="detail">{one.detail}</span>
                </div>
              ))}
            </div>
          );
        })}
      </div>
    </Modal>
  );
}
