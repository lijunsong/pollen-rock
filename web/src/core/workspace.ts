import type { ChangedEvent, Entry } from '../protocol/messages';
import { ActivityLog } from './activity';
import type { Api } from './api';
import { currentTrace, DocumentSession, selectedCommand } from './document';
import { DraftRunner, PreviewQueue } from './draft';
import { isConflict, isNotFound, messageOf } from './errors';
import { Headings } from './headings';
import { TagLibrary } from './library';
import type { Section } from './listing';
import type { NewEntry } from './newFile';
import { ancestors, isWithin, joinPath, movedPath, nameOf, outputOf, parentOf, stem } from './paths';
import type { Span } from './positions';
import { ServerControl } from './server';
import { DEFAULT_SETTINGS, type Settings } from './settings';
import { Store } from './store';
import type { Trace } from './trace';

const RECONNECT_DELAY = 2000;

export type Screen = 'write' | 'tags' | 'server';
/** Writing, writing with the page beside it, or looking at the page. */
export type Layout = 'text' | 'both' | 'page';
/**
 * Where the side bar is shown or not, each on its own: it steps aside for a page
 * and is back with the text. On a narrow screen it covers everything else.
 */
type Place = 'text' | 'page' | 'elsewhere' | 'narrow';

export interface WorkspaceState {
  /** Entries of every directory that has been opened, by path; "" is the root. */
  readonly directories: ReadonlyMap<string, readonly Entry[]>;
  readonly expanded: ReadonlySet<string>;
  readonly collapsed: ReadonlySet<Section>;
  /** Files stay in one place, so that switching keeps undo and scrolling. */
  readonly tabs: readonly DocumentSession[];
  readonly document: DocumentSession | null;
  /** The document whose page is shown: the last one that has a page. */
  readonly page: DocumentSession | null;
  /** The file or directory last clicked, which commands such as Delete are about. */
  readonly selected: Selection | null;
  readonly screen: Screen;
  /** What was asked for. `shownLayout` is what there is to show. */
  readonly layout: Layout;
  readonly sideBar: Readonly<Record<Place, boolean>>;
  /** There is no room for two things side by side. */
  readonly isNarrow: boolean;
  /** Someone is typing, so everything but the text steps back. */
  readonly isCalm: boolean;
  /** Of a maximized editing area, what someone reached for. It is in front of the text until they leave it. */
  readonly peek: 'tabs' | 'sideBar' | null;
  /** The tag shown on the screen of tags, by its id. */
  readonly tag: string | null;
  readonly dialog: Dialog | null;
  /** Something the user should know, shown until dismissed. */
  readonly notice: string | null;
}

export interface Selection {
  readonly path: string;
  readonly kind: Entry['kind'];
}

/** Something in front of everything else. */
export type Dialog =
  | { readonly kind: 'find' | 'settings' }
  | { readonly kind: 'new'; readonly directory: string; readonly error: string | null }
  | { readonly kind: 'move'; readonly path: string; readonly output: string | null; readonly error: string | null }
  | {
      readonly kind: 'delete';
      readonly path: string;
      readonly entry: Entry['kind'];
      readonly output: string | null;
      readonly error: string | null;
    }; // `output`: the rendered file that will be deleted too. `error`: why the last try did not work.

/** The layout that fits what is open: a file without a page has at most that of another one beside it. */
export function shownLayout({ layout, page, document, isNarrow }: WorkspaceState): Layout {
  if (!page || layout === 'text') return 'text';
  if (layout === 'page' && page === document) return 'page';
  return isNarrow ? 'text' : 'both';
}

/** Whether there is an editing area to maximize. */
export function canMaximize({ screen, document }: WorkspaceState): boolean {
  return screen === 'write' && document !== null;
}

/** Whether only the text is shown, and in front of it what is in `peek`. */
export function isMaximized(state: WorkspaceState, { maximize }: Settings): boolean {
  return maximize && canMaximize(state);
}

/** Whether the side bar has a place of its own. */
export function showsSideBar(state: WorkspaceState, settings: Settings): boolean {
  return !isMaximized(state, settings) && state.sideBar[placeOf(state)];
}

function placeOf(state: WorkspaceState): Place {
  if (state.isNarrow) return 'narrow';
  if (state.screen !== 'write') return 'elsewhere';
  return shownLayout(state) === 'text' ? 'text' : 'page';
}

/** The whole application, without its user interface. */
export class Workspace {
  readonly state = new Store<WorkspaceState>({
    directories: new Map(),
    expanded: new Set(),
    collapsed: new Set(),
    tabs: [],
    document: null,
    page: null,
    selected: null,
    screen: 'write',
    layout: 'text',
    sideBar: { text: true, page: false, elsewhere: true, narrow: true },
    isNarrow: false,
    isCalm: false,
    peek: null,
    tag: null,
    dialog: null,
    notice: null,
  });
  readonly activity = new ActivityLog();
  readonly server: ServerControl;
  readonly library: TagLibrary;
  readonly headings = new Headings();
  readonly previews: PreviewQueue;
  /** Shows a suggestion on the page before it is chosen. */
  readonly draft: DraftRunner;
  /** Documents to run when they are shown again, because something they use changed. */
  readonly #stale = new Set<DocumentSession>();
  #opening = 0;
  #answering = false;

  constructor(
    readonly api: Api,
    readonly settings = new Store<Settings>(DEFAULT_SETTINGS),
  ) {
    this.server = new ServerControl(api, this.activity);
    this.library = new TagLibrary(api);
    this.previews = new PreviewQueue(api);
    this.draft = new DraftRunner(this.previews);
  }

  /** Reads what the first screen needs. */
  async start(): Promise<void> {
    await Promise.all([this.refresh(), this.server.check(), this.library.load()]);
  }

  // ------------------------------------------------------------ documents

  /** Opens a file, at a place in it if given, after saving the current one. Stays put if that fails. */
  async open(path: string, goal?: Span): Promise<void> {
    const request = ++this.#opening;
    this.#turnTo({ selected: { path, kind: 'file' }, screen: 'write' });
    const { document: previous, tabs } = this.state.get();
    if (previous?.path !== path) {
      try {
        await saved(previous);
      } catch (error) {
        this.#showError(error);
        return;
      }
      if (request !== this.#opening) return; // another file was chosen meanwhile
      const known = tabs.find((tab) => tab.path === path);
      const document = known ?? new DocumentSession(path, this.api, this.#onBuilt);
      this.draft.reset();
      this.state.update({ tabs: known ? tabs : [...tabs, document], notice: null });
      this.#show(document);
      if (!known) await document.load();
    }
    const { document } = this.state.get();
    if (document?.path !== path || request !== this.#opening) return;
    this.#show(document); // now it is known whether it has a page
    if (goal) {
      document.goTo(goal);
      if (this.state.get().layout === 'page') this.setLayout('both');
    }
  }

  /** Goes from the page to what is selected on it, right after the name of the command. */
  async editSelected(): Promise<void> {
    const { page } = this.state.get();
    const command = page && selectedCommand(page.state.get());
    if (!command) return;
    const at = command.head?.to ?? command.from;
    await this.open(page.path, { from: at, to: at });
  }

  #show(document: DocumentSession): void {
    const hasPage = document.state.get().buildable;
    this.state.update({ document, ...(hasPage && { page: document }) });
    if (this.#stale.delete(document)) void document.build();
  }

  /** Closes a tab after saving it, and shows the one next to it. */
  async close(document: DocumentSession): Promise<void> {
    try {
      await saved(document);
    } catch (error) {
      this.#showError(error);
      return;
    }
    this.#drop([document]);
  }

  #drop(gone: readonly DocumentSession[]): void {
    const { tabs, document, page } = this.state.get();
    for (const session of gone) {
      session.close();
      this.#stale.delete(session);
    }
    const left = tabs.filter((tab) => !gone.includes(tab));
    const isShown = document !== null && !gone.includes(document);
    const place = document ? tabs.indexOf(document) : 0;
    const next = isShown ? document : (left[Math.min(place, left.length - 1)] ?? null);
    this.state.update({
      tabs: left,
      document: next,
      page: page && !gone.includes(page) ? page : null,
      isCalm: false,
      ...(!isShown && { selected: next && { path: next.path, kind: 'file' } }),
    });
    if (next) this.#show(next);
  }

  readonly #onBuilt = (document: DocumentSession, trace: Trace): void => {
    const { path } = document;
    this.headings.learn(trace, path, this.library.state.get().index);
    // A build that started before a suggestion was chosen does not have it
    if (document === this.state.get().page && currentTrace(document.state.get())) this.draft.built();
    if (trace.error) {
      this.activity.add(`${path}: ${trace.error.message}`, { path, position: trace.error.spans[0]?.from ?? null });
    } else {
      this.activity.add(`Rendered ${document.state.get().preview?.output ?? path}`);
    }
  };

  /** Files with changes that are not saved yet. */
  unsaved(): DocumentSession[] {
    return this.state.get().tabs.filter((tab) => tab.isDirty());
  }

  // ------------------------------------------------------------ screens

  showScreen(screen: Screen): void {
    this.draft.reset();
    this.#turnTo({ screen });
    if (screen === 'tags') this.#setSideBar(true); // which lists them
  }

  setLayout(layout: Layout): void {
    this.#turnTo({ layout, screen: 'write' });
  }

  /** Shows the page this way, or goes back to writing if it is shown this way already. */
  toggleLayout(layout: 'both' | 'page'): void {
    const state = this.state.get();
    this.setLayout(state.screen === 'write' && shownLayout(state) === layout ? 'text' : layout);
  }

  showTag(id: string | null): void {
    this.showScreen('tags');
    this.#turnTo({ tag: id });
  }

  toggleSideBar(): void {
    const state = this.state.get();
    const settings = this.settings.get();
    if (isMaximized(state, settings)) this.peekAt(state.peek === 'sideBar' ? null : 'sideBar');
    else this.#setSideBar(state.isCalm || !showsSideBar(state, settings)); // nobody hides what they do not see
  }

  /** Shows something in front of a maximized editing area, or nothing. */
  peekAt(peek: WorkspaceState['peek']): void {
    if (peek !== this.state.get().peek) this.state.update({ peek, isCalm: false });
  }

  toggleFocus(): void {
    this.settings.update({ focus: !this.settings.get().focus });
  }

  toggleMaximize(): void {
    this.state.update({ peek: null });
    this.settings.update({ maximize: !this.settings.get().maximize });
  }

  /** Typing makes everything calm. Going for something else, or changing what is shown, ends it. */
  setCalm(isCalm: boolean): void {
    if (isCalm !== this.state.get().isCalm) this.state.update({ isCalm, peek: null }); // asked for with every letter
  }

  setNarrow(isNarrow: boolean): void {
    this.state.update({ isNarrow });
  }

  #setSideBar(isShown: boolean): void {
    const state = this.state.get();
    this.state.update({ sideBar: { ...state.sideBar, [placeOf(state)]: isShown }, isCalm: false });
  }

  /** Shows something else. On a narrow screen, the side bar is in front of that. */
  #turnTo(change: Partial<WorkspaceState>): void {
    const { isNarrow, sideBar, screen, peek } = this.state.get();
    this.state.update({
      ...change,
      isCalm: false,
      peek: isNarrow || (change.screen ?? screen) !== 'write' ? null : peek,
      ...(isNarrow && { sideBar: { ...sideBar, narrow: false } }),
    });
  }

  // ------------------------------------------------------------ files

  toggleSection(section: Section): void {
    const collapsed = new Set(this.state.get().collapsed);
    if (!collapsed.delete(section)) collapsed.add(section);
    this.state.update({ collapsed });
  }

  async toggleDirectory(path: string): Promise<void> {
    this.state.update({ selected: { path, kind: 'directory' } });
    const expanded = new Set(this.state.get().expanded);
    if (expanded.delete(path)) {
      this.state.update({ expanded });
      return;
    }
    await this.#fetch([path]);
    if (this.state.get().directories.has(path)) {
      this.state.update({ expanded: new Set(this.state.get().expanded).add(path) });
    } else {
      await this.refresh();
    }
  }

  select(selected: Selection): void {
    this.state.update({ selected });
  }

  /** Lists the project root and every expanded directory again. */
  refresh(): Promise<void> {
    return this.#fetch(['', ...this.state.get().expanded]);
  }

  /** Follows changes that other programs make to the project, until aborted. */
  async watch(signal: AbortSignal): Promise<void> {
    const isOver = () => signal.aborted;
    while (!isOver()) {
      let connected = 0;
      try {
        for await (const event of this.api.watch(signal)) {
          if (event.type === 'changed') {
            await this.#follow(event);
          } else {
            connected++;
            // Changes from here on are reported; look for those from before
            await Promise.all([this.start(), ...this.state.get().tabs.map((tab) => tab.sync())]);
          }
        }
      } catch {
        // The server stopped, or we were told to
      }
      if (isOver()) return;
      if (connected > 0) this.server.lost();
      await new Promise((resolve) => setTimeout(resolve, RECONNECT_DELAY));
    }
  }

  async #follow(event: ChangedEvent): Promise<void> {
    const { added, removed, modified } = event;
    const paths = [...added, ...removed, ...modified];
    // The directories that list something else now, or are gone themselves
    const touched = new Set([...added, ...removed].flatMap((path) => [path, parentOf(path)]));
    const { index: before } = this.library.state.get();
    await Promise.all([
      this.#fetch(['', ...this.state.get().expanded].filter((path) => touched.has(path))),
      this.library.follow(event),
    ]);
    const { index } = this.library.state.get();
    const { tabs, document, page } = this.state.get();
    for (const tab of tabs) {
      const isNew = paths.includes(tab.path) && (await tab.sync());
      if (isNew) this.activity.add(`Loaded ${tab.path}, which another program changed`);
      // Building writes the output. If that is a template, it must not start a build.
      const own = [tab.path, ...index.outputsOf(tab.path)];
      const isAffected = paths.some((path) => !own.includes(path) && (before.affects(path, tab.path) || index.affects(path, tab.path)));
      // Unsaved changes will be built once they are saved
      if (!isAffected || isNew || tab.isDirty()) continue;
      if (tab === document || tab === page) void tab.build();
      else this.#stale.add(tab);
    }
    if (paths.some((path) => path.endsWith('.rkt'))) this.draft.refresh();
  }

  dismissNotice(): void {
    this.state.update({ notice: null });
  }

  openDialog(kind: 'find' | 'settings'): void {
    this.state.update({ dialog: { kind } });
  }

  closeDialog(): void {
    this.state.update({ dialog: null });
  }

  /** Asks what to make, next to or inside what is selected. */
  askForNew(): void {
    const { selected } = this.state.get();
    const directory = selected?.kind === 'directory' ? selected.path : parentOf(selected?.path ?? '');
    this.state.update({ dialog: { kind: 'new', directory, error: null } });
  }

  /** Asks where to move what is selected. */
  askForMove(): void {
    const path = this.state.get().selected?.path;
    if (path === undefined) return;
    this.state.update({ dialog: { kind: 'move', path, output: this.#doomedOutput(path), error: null } });
  }

  /** Asks whether to delete what is selected. */
  askForDelete(): void {
    const { selected } = this.state.get();
    if (!selected) return;
    const { path, kind: entry } = selected;
    this.state.update({ dialog: { kind: 'delete', path, entry, output: this.#doomedOutput(path), error: null } });
  }

  /** The file that will be deleted together with a source, if there is one. */
  #doomedOutput(source: string): string | null {
    const output = outputOf(source);
    if (output === null || !this.settings.get().deleteOutput) return null;
    const entries = this.state.get().directories.get(parentOf(output)) ?? [];
    return entries.some(({ name }) => name === nameOf(output)) ? output : null;
  }

  async create({ path, text }: NewEntry): Promise<void> {
    const isDone = await this.#answer(() => (text === null ? this.api.createDirectory(path) : this.api.write(path, text, null)));
    if (!isDone) return;
    await this.#reveal(path);
    if (text === null) this.select({ path, kind: 'directory' });
    else await this.open(path);
  }

  async moveTo(to: string): Promise<void> {
    const { dialog } = this.state.get();
    if (dialog?.kind !== 'move') return;
    if (await this.#answer(() => this.#move(dialog.path, to))) await this.#reveal(to);
  }

  async confirmDelete(): Promise<void> {
    const { dialog } = this.state.get();
    if (dialog?.kind !== 'delete') return;
    if (await this.#answer(() => this.#delete(dialog.path))) await this.refresh();
  }

  /** Does what a dialog was for. If that fails, the dialog stays and says why. */
  async #answer(action: () => Promise<unknown>): Promise<boolean> {
    if (this.#answering) return false;
    this.#answering = true;
    try {
      await action();
      this.closeDialog();
      return true;
    } catch (error) {
      const { dialog } = this.state.get();
      if (dialog && 'error' in dialog) this.state.update({ dialog: { ...dialog, error: messageOf(error) } });
      return false;
    } finally {
      this.#answering = false;
    }
  }

  /** Moves something into a directory, keeping its name. */
  async moveInto(path: string, directory: string): Promise<void> {
    const to = joinPath(directory, nameOf(path));
    if (to === path || isWithin(directory, path)) return;
    try {
      await this.#move(path, to);
      await this.#reveal(to);
    } catch (error) {
      this.#showError(error);
    }
  }

  /** Copies the selected file under a free name, and opens the copy. */
  async duplicate(): Promise<void> {
    const { selected, tabs } = this.state.get();
    if (selected?.kind !== 'file') return;
    try {
      await saved(tabs.find((tab) => tab.path === selected.path) ?? null);
      const { content } = await this.api.read(selected.path);
      const { to } = stem(selected.path);
      for (let n = 1; ; n++) {
        const path = `${selected.path.slice(0, to)}-copy${n === 1 ? '' : String(n)}${selected.path.slice(to)}`;
        try {
          await this.api.write(path, content, null);
        } catch (error) {
          if (isConflict(error)) continue; // taken
          throw error;
        }
        await this.refresh();
        await this.open(path);
        return;
      }
    } catch (error) {
      this.#showError(error);
    }
  }

  async #move(from: string, to: string): Promise<void> {
    const open = this.state.get().tabs.filter((tab) => isWithin(tab.path, from));
    for (const tab of open) await saved(tab);
    // One move, which every open file that is part of it waits for
    let moving: Promise<void> | undefined;
    const move = () => (moving ??= this.api.move(from, to, this.settings.get().deleteOutput));
    if (open.length === 0) await move();
    else await Promise.all(open.map((tab) => tab.relocate(movedPath(tab.path, from, to), move)));
    const { expanded, selected, document } = this.state.get();
    this.state.update({
      expanded: new Set([...expanded].map((path) => movedPath(path, from, to))),
      selected: selected && { ...selected, path: movedPath(selected.path, from, to) },
    });
    if (document && open.includes(document)) this.#show(document);
  }

  async #delete(path: string): Promise<void> {
    await this.api.delete(path, this.settings.get().deleteOutput);
    this.#drop(this.state.get().tabs.filter((tab) => isWithin(tab.path, path)));
    const { selected } = this.state.get();
    if (selected && isWithin(selected.path, path)) this.state.update({ selected: null });
  }

  // ------------------------------------------------------------ server

  /** Forgets what Pollen saved and loads all Racket code again, for when a page looks wrong. */
  /** Runs the page again too: a build that was going on may have lost its files. */
  async resetCache(): Promise<void> {
    if (await this.server.clean()) await this.state.get().page?.build();
  }

  async resetAndRestart(): Promise<void> {
    if (await this.server.clean()) await this.restartServer();
  }

  async restartServer(): Promise<void> {
    if (!(await this.server.restart())) return;
    await this.state.get().page?.build();
  }

  #showError(error: unknown): void {
    this.state.update({ notice: messageOf(error) });
  }

  /** Refreshes the tree with the directories that a path is in open. */
  async #reveal(path: string): Promise<void> {
    this.state.update({ expanded: new Set([...this.state.get().expanded, ...ancestors(path)]), collapsed: new Set() });
    await this.refresh();
  }

  async #fetch(paths: string[]): Promise<void> {
    await Promise.all(
      paths.map(async (path) => {
        try {
          const { entries } = await this.api.list(path);
          const directories = new Map(this.state.get().directories);
          directories.set(path, sortEntries(entries.filter(isInteresting)));
          this.state.update({ directories });
        } catch (error) {
          if (path !== '' && isNotFound(error)) this.#forget(path);
          else this.#showError(error);
        }
      }),
    );
  }

  /** Drops a directory that is gone. */
  #forget(path: string): void {
    const directories = new Map(this.state.get().directories);
    const expanded = new Set(this.state.get().expanded);
    directories.delete(path);
    expanded.delete(path);
    this.state.update({ directories, expanded });
  }
}

async function saved(document: DocumentSession | null): Promise<void> {
  if (document && !(await document.save())) {
    throw new Error(`${document.path} has changes that could not be saved.`);
  }
}

function isInteresting({ name, kind }: Entry): boolean {
  return !name.startsWith('.') && !(kind === 'directory' && name === 'compiled');
}

function sortEntries(entries: readonly Entry[]): Entry[] {
  const rank = (entry: Entry) => (entry.kind === 'directory' ? 0 : 1);
  return [...entries].sort((a, b) => rank(a) - rank(b) || a.name.localeCompare(b.name));
}
