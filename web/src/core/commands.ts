import type { Workspace } from './workspace';

/**
 * Something the user can do. Buttons, keyboard shortcuts and tests all go
 * through this list, so a new action is defined once, here.
 */
export interface AppCommand {
  readonly id: string;
  readonly title: string;
  /** "Mod" is Command on a Mac and Control elsewhere. */
  readonly shortcut?: string;
  /** The toolbar that shows it. Others appear where they are relevant. */
  readonly toolbar?: 'document' | 'files';
  isEnabled(workspace: Workspace): boolean;
  run(workspace: Workspace): unknown;
}

const saveKind = (workspace: Workspace) => workspace.state.get().document?.state.get().save.kind;
const inConflict = (workspace: Workspace) => saveKind(workspace) === 'conflict';

const hasSelection = (workspace: Workspace) => workspace.state.get().selected !== null;

const list = [
  {
    id: 'document.save',
    title: 'Save',
    shortcut: 'Mod+S',
    toolbar: 'document',
    isEnabled: (workspace) => ['unsaved', 'failed'].includes(saveKind(workspace) ?? ''),
    run: async (workspace) => workspace.state.get().document?.save(),
  },
  {
    id: 'document.build',
    title: 'Run again',
    shortcut: 'Mod+Enter',
    toolbar: 'document',
    isEnabled: (workspace) => workspace.state.get().document?.state.get().buildable ?? false,
    run: async (workspace) => {
      const document = workspace.state.get().document;
      if (document?.isDirty()) await document.save(); // which builds
      else await document?.build();
    },
  },
  {
    id: 'document.reload',
    title: 'Load the version on disk',
    isEnabled: inConflict,
    run: async (workspace) => workspace.state.get().document?.load(),
  },
  {
    id: 'document.keepMine',
    title: 'Keep my version',
    isEnabled: inConflict,
    run: async (workspace) => workspace.state.get().document?.keepMine(),
  },
  {
    id: 'file.create',
    title: 'New file',
    toolbar: 'files',
    isEnabled: () => true,
    run: (workspace) => { workspace.askForNew('newFile'); },
  },
  {
    id: 'directory.create',
    title: 'New folder',
    toolbar: 'files',
    isEnabled: () => true,
    run: (workspace) => { workspace.askForNew('newDirectory'); },
  },
  {
    id: 'entry.move',
    title: 'Rename',
    toolbar: 'files',
    isEnabled: hasSelection,
    run: (workspace) => { workspace.askForMove(); },
  },
  {
    id: 'entry.trash',
    title: 'Delete',
    toolbar: 'files',
    isEnabled: hasSelection,
    run: (workspace) => workspace.trashSelected(),
  },
  {
    id: 'entry.restore',
    title: 'Undo',
    isEnabled: (workspace) => workspace.state.get().notice?.kind === 'trashed',
    run: (workspace) => workspace.restore(),
  },
  {
    id: 'project.refresh',
    title: 'Refresh files',
    isEnabled: () => true,
    run: (workspace) => workspace.refresh(),
  },
] as const satisfies readonly AppCommand[];

export type CommandId = (typeof list)[number]['id'];

export const commands: readonly AppCommand[] = list;

export function getCommand(id: CommandId): AppCommand {
  const command = commands.find((candidate) => candidate.id === id);
  if (!command) throw new Error(`Unknown command ${id}`);
  return command;
}

export interface KeyPress {
  readonly key: string;
  readonly metaKey: boolean;
  readonly ctrlKey: boolean;
  readonly shiftKey: boolean;
  readonly altKey: boolean;
}

export function commandForKey(press: KeyPress, isMac: boolean): AppCommand | undefined {
  const mod = isMac ? press.metaKey && !press.ctrlKey : press.ctrlKey && !press.metaKey;
  if (!mod || press.altKey) return undefined;
  const pressed = `Mod+${press.shiftKey ? 'Shift+' : ''}${press.key}`.toLowerCase();
  return commands.find((command) => command.shortcut?.toLowerCase() === pressed);
}
