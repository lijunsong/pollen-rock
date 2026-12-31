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

type Options = Partial<Pick<AppCommand, 'shortcut' | 'hidden' | 'isEnabled'>>;

function group(group: AppCommand['group']) {
  return <Id extends string>(id: Id, title: string, run: AppCommand['run'], options: Options = {}) =>
    ({ id, title, group, run, isEnabled: always, ...options });
}

const server = group('Server');
const file = group('File');
const view = group('View');
const documentCommand = group('Document');

const list = [
  // The search box shows the first ones before anything is typed
  server('server.resetAndRestart', 'Reset cache and restart', (w) => w.resetAndRestart(), { isEnabled: isRunning }),
  server('project.render', 'Render project', (w) => {
    w.showScreen('server');
    return w.server.render();
  }, { isEnabled: canRender }),
  file('entry.create', 'New file or folder', (w) => { w.askForNew(); }),
  view('view.page', 'Output only', (w) => { w.toggleLayout('page'); }, { shortcut: 'Mod+E', isEnabled: isOnPage }),
  view('find', 'Find a file, tag or command', (w) => { w.openDialog('find'); }, { shortcut: 'Mod+K', hidden: true }),
  documentCommand('document.save', 'Save', async (w) => w.state.get().document?.save(), {
    shortcut: 'Mod+S',
    isEnabled: (w) => ['unsaved', 'failed'].includes(saveKind(w) ?? ''),
  }),
  documentCommand('document.build', 'Render again', (w) => w.buildAgain(), {
    shortcut: 'Mod+Enter',
    isEnabled: (w) => {
      const state = w.state.get();
      return state.page !== null && showsResult(state, state.page);
    },
  }),
  documentCommand('document.close', 'Close this file', async (w) => {
    const { document } = w.state.get();
    if (document) await w.close(document);
  }, { isEnabled: (w) => w.state.get().document !== null }),
  documentCommand('document.reload', 'Load the version on disk', async (w) => w.state.get().document?.load(),
    { hidden: true, isEnabled: inConflict }),
  documentCommand('document.keepMine', 'Keep my version', async (w) => w.state.get().document?.keepMine(),
    { hidden: true, isEnabled: inConflict }),
  file('entry.move', 'Rename or move', (w) => { w.askForMove(); }, { isEnabled: hasSelection }),
  file('entry.duplicate', 'Duplicate', (w) => w.duplicate(), { isEnabled: (w) => w.state.get().selected?.kind === 'file' }),
  file('entry.delete', 'Delete', (w) => { w.askForDelete(); }, { isEnabled: hasSelection }),
  view('view.both', 'Side by side', (w) => { w.toggleLayout('both'); }, {
    shortcut: 'Mod+\\',
    isEnabled: (w) => hasPage(w) && !w.state.get().isNarrow,
  }),
  view('view.sideBar', 'Files', (w) => { w.toggleSideBar(); }, { shortcut: 'Mod+B' }),
  view('view.focus', 'Focus', (w) => { w.toggleFocus(); }, { shortcut: 'Mod+D', isEnabled: isWritingProse }),
  view('view.maximize', 'Maximize editing area', (w) => { w.toggleMaximize(); }, {
    shortcut: 'Mod+Shift+F',
    isEnabled: (w) => canMaximize(w.state.get()),
  }),
  documentCommand('document.editSelected', 'Edit in the text', (w) => w.editSelected(), {
    hidden: true,
    isEnabled: (w) => {
      const state = w.state.get();
      return shownLayout(state) === 'page' && state.page?.state.get().selected !== null;
    },
  }),
  view('view.write', 'Back to writing', (w) => { w.setLayout('text'); }),
  view('view.tags', 'Tags', (w) => { w.showScreen(w.state.get().screen === 'tags' ? 'write' : 'tags'); }),
  view('view.server', 'Project server', (w) => { w.showScreen('server'); }),
  view('settings', 'Settings', (w) => { w.openDialog('settings'); }),
  server('server.reset', 'Reset cache', (w) => w.resetCache(), { isEnabled: isRunning }),
  server('server.restart', 'Restart server', (w) => w.restartServer(), { isEnabled: isRunning }),
  server('project.resetAndRender', 'Reset cache and render project', (w) => {
    w.showScreen('server');
    return w.resetAndRender();
  }, { isEnabled: canRender }),
  server('project.stopRendering', 'Stop rendering', (w) => w.server.stopRendering(), { isEnabled: isRendering }),
];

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
