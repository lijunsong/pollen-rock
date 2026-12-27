import { dialectOf, isProse } from './languages';
import { canMaximize, shownLayout, showsResult, type Workspace } from './workspace';

/**
 * Something the user can do. Buttons, keyboard shortcuts, the search box and
 * tests all go through this list, so a new action is defined once, here.
 */
export interface AppCommand {
  readonly id: string;
  readonly title: string;
  readonly group: 'File' | 'Document' | 'View' | 'Server';
  /** "Mod" is Command on a Mac and Control elsewhere. */
  readonly shortcut?: string;
  /** Not offered in the search box, because it makes sense in one place only. */
  readonly hidden?: boolean;
  isEnabled(workspace: Workspace): boolean;
  run(workspace: Workspace): unknown;
}

const saveKind = (workspace: Workspace) => workspace.state.get().document?.state.get().save.kind;
const inConflict = (workspace: Workspace) => saveKind(workspace) === 'conflict';
const hasSelection = (workspace: Workspace) => workspace.state.get().selected !== null;
const hasPage = (workspace: Workspace) => workspace.state.get().page !== null;
/** Whether the open file is the one whose page is shown. */
const isOnPage = (workspace: Workspace) => hasPage(workspace) && workspace.state.get().page === workspace.state.get().document;
const isRunning = (workspace: Workspace) => workspace.server.state.get().status === 'running';
const isRendering = (workspace: Workspace) => workspace.server.state.get().rendering?.status === 'running';
const canRender = (workspace: Workspace) => isRunning(workspace) && !isRendering(workspace);
const always = () => true;
/** Whether text is being written that is not code. */
const isWritingProse = (workspace: Workspace) => {
  const state = workspace.state.get();
  const document = state.document?.state.get();
  return state.screen === 'write' && shownLayout(state) !== 'page' && document !== undefined
    && isProse(document.path, dialectOf(document.path, document.text));
};

const list = [
  // The search box shows the first ones before anything is typed
  {
    id: 'server.resetAndRestart',
    title: 'Reset cache and restart',
    group: 'Server',
    isEnabled: isRunning,
    run: (workspace) => workspace.resetAndRestart(),
  },
  {
    id: 'project.render',
    title: 'Render project',
    group: 'Server',
    isEnabled: canRender,
    run: (workspace) => {
      workspace.showScreen('server');
      return workspace.server.render();
    },
  },
  {
    id: 'entry.create',
    title: 'New file or folder',
    group: 'File',
    isEnabled: always,
    run: (workspace) => { workspace.askForNew(); },
  },
  {
    id: 'view.page',
    title: 'Output only',
    group: 'View',
    shortcut: 'Mod+E',
    isEnabled: isOnPage,
    run: (workspace) => { workspace.toggleLayout('page'); },
  },
  {
    id: 'find',
    title: 'Find a file, tag or command',
    group: 'View',
    shortcut: 'Mod+K',
    hidden: true,
    isEnabled: always,
    run: (workspace) => { workspace.openDialog('find'); },
  },
  {
    id: 'document.save',
    title: 'Save',
    group: 'Document',
    shortcut: 'Mod+S',
    isEnabled: (workspace) => ['unsaved', 'failed'].includes(saveKind(workspace) ?? ''),
    run: async (workspace) => workspace.state.get().document?.save(),
  },
  {
    id: 'document.build',
    title: 'Render again',
    group: 'Document',
    shortcut: 'Mod+Enter',
    isEnabled: (workspace) => {
      const state = workspace.state.get();
      return state.page !== null && showsResult(state, state.page);
    },
    run: (workspace) => workspace.buildAgain(),
  },
  {
    id: 'document.close',
    title: 'Close this file',
    group: 'Document',
    isEnabled: (workspace) => workspace.state.get().document !== null,
    run: async (workspace) => {
      const { document } = workspace.state.get();
      if (document) await workspace.close(document);
    },
  },
  {
    id: 'document.reload',
    title: 'Load the version on disk',
    group: 'Document',
    hidden: true,
    isEnabled: inConflict,
    run: async (workspace) => workspace.state.get().document?.load(),
  },
  {
    id: 'document.keepMine',
    title: 'Keep my version',
    group: 'Document',
    hidden: true,
    isEnabled: inConflict,
    run: async (workspace) => workspace.state.get().document?.keepMine(),
  },
  {
    id: 'entry.move',
    title: 'Rename or move',
    group: 'File',
    isEnabled: hasSelection,
    run: (workspace) => { workspace.askForMove(); },
  },
  {
    id: 'entry.duplicate',
    title: 'Duplicate',
    group: 'File',
    isEnabled: (workspace) => workspace.state.get().selected?.kind === 'file',
    run: (workspace) => workspace.duplicate(),
  },
  {
    id: 'entry.delete',
    title: 'Delete',
    group: 'File',
    isEnabled: hasSelection,
    run: (workspace) => { workspace.askForDelete(); },
  },
  {
    id: 'view.both',
    title: 'Side by side',
    group: 'View',
    shortcut: 'Mod+\\',
    isEnabled: (workspace) => hasPage(workspace) && !workspace.state.get().isNarrow,
    run: (workspace) => { workspace.toggleLayout('both'); },
  },
  {
    id: 'view.sideBar',
    title: 'Files',
    group: 'View',
    shortcut: 'Mod+B',
    isEnabled: always,
    run: (workspace) => { workspace.toggleSideBar(); },
  },
  {
    id: 'view.focus',
    title: 'Focus on paragraph',
    group: 'View',
    shortcut: 'Mod+D',
    isEnabled: isWritingProse,
    run: (workspace) => { workspace.toggleFocus(); },
  },
  {
    id: 'view.maximize',
    title: 'Maximize editing area',
    group: 'View',
    shortcut: 'Mod+Shift+F',
    isEnabled: (workspace) => canMaximize(workspace.state.get()),
    run: (workspace) => { workspace.toggleMaximize(); },
  },
  {
    id: 'document.editSelected',
    title: 'Edit in the text',
    group: 'Document',
    hidden: true,
    isEnabled: (workspace) => {
      const state = workspace.state.get();
      return shownLayout(state) === 'page' && state.page?.state.get().selected !== null;
    },
    run: (workspace) => workspace.editSelected(),
  },
  {
    id: 'view.write',
    title: 'Back to writing',
    group: 'View',
    isEnabled: always,
    run: (workspace) => { workspace.setLayout('text'); },
  },
  {
    id: 'view.tags',
    title: 'Tags',
    group: 'View',
    isEnabled: always,
    run: (workspace) => { workspace.showScreen(workspace.state.get().screen === 'tags' ? 'write' : 'tags'); },
  },
  {
    id: 'view.server',
    title: 'Project server',
    group: 'View',
    isEnabled: always,
    run: (workspace) => { workspace.showScreen('server'); },
  },
  {
    id: 'settings',
    title: 'Settings',
    group: 'View',
    isEnabled: always,
    run: (workspace) => { workspace.openDialog('settings'); },
  },
  {
    id: 'server.reset',
    title: 'Reset cache',
    group: 'Server',
    isEnabled: isRunning,
    run: (workspace) => workspace.resetCache(),
  },
  {
    id: 'server.restart',
    title: 'Restart server',
    group: 'Server',
    isEnabled: isRunning,
    run: (workspace) => workspace.restartServer(),
  },
  {
    id: 'project.resetAndRender',
    title: 'Reset cache and render project',
    group: 'Server',
    isEnabled: canRender,
    run: (workspace) => {
      workspace.showScreen('server');
      return workspace.resetAndRender();
    },
  },
  {
    id: 'project.stopRendering',
    title: 'Stop rendering',
    group: 'Server',
    isEnabled: isRendering,
    run: (workspace) => workspace.server.stopRendering(),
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
