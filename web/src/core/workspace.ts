import type { OpenDocument, Role } from '../protocol/messages';
import { ActivityLog } from './activity';
import type { Api } from './api';
import { Bookmarks } from './bookmarks';
import { currentTrace, DocumentSession, selectedCommand, type Goal } from './document';
import { DraftRunner, PreviewQueue } from './draft';
import { isConflict, isNotFound, messageOf } from './errors';
import { Headings } from './headings';
import { startOf } from './languages';
import { TagLibrary } from './library';
import type { NewEntry } from './newFile';
import { ancestors, isSource, isWithin, joinPath, movedPath, nameOf, outputOf, parentOf, stem } from './paths';
import { editBetween, type Place } from './positions';
import { ServerControl } from './server';
import type { Route } from './route';
import { DEFAULT_SETTINGS, type Settings } from './settings';
import { Store } from './store';
import { ProjectSync } from './sync';
import type { Trace } from './trace';

/** Of how many tags the details are fetched before they are needed. */
const LIKELY_TAGS = 30;

/** The two parts of the list of files: what Pollen renders, and the rest. */
export type Section = 'sources' | 'others';

export type Screen = 'write' | 'tags' | 'server';
/** Writing, writing with the page beside it, or looking at the page. */
export type Layout = 'text' | 'both' | 'page';
/**
 * Where the side bar is shown or not, each on its own: it steps aside for a page
 * and is back with the text. On a narrow screen it covers everything else.
 */
type Spot = 'text' | 'page' | 'elsewhere' | 'narrow';

export interface WorkspaceState {
  readonly expanded: ReadonlySet<string>;
  readonly collapsed: ReadonlySet<Section>;
  /** Files stay in one place, so that switching keeps undo and scrolling. */
  readonly tabs: readonly DocumentSession[];
  readonly document: DocumentSession | null;
  /** The path of the file that will be in `document` once the one there is saved. */
  readonly opening: string | null;
  /** The document whose page is shown: the last one that has a page. */
  readonly page: DocumentSession | null;
  /** The file or directory last clicked, which commands such as Delete are about. */
  readonly selected: Selection | null;
  readonly screen: Screen;
  /** We are finding out where someone was last, so nothing is shown yet that they would only see for a moment. */
  readonly isArriving: boolean;
  /** What was asked for. `shownLayout` is what there is to show. */
  readonly layout: Layout;
  readonly sideBar: Readonly<Record<Spot, boolean>>;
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
  readonly kind: 'file' | 'directory';
}

/** Something in front of everything else. */
export type Dialog =
  | { readonly kind: 'find' | 'settings' }
  | { readonly kind: 'new'; readonly directory: string; readonly error: string | null }
  | { readonly kind: 'move'; readonly path: string; readonly output: string | null; readonly error: string | null }
  | {
      readonly kind: 'delete';
      readonly path: string;
      readonly entry: Selection['kind'];
      readonly output: string | null;
      readonly error: string | null;
    }; // `output`: the rendered file that will be deleted too. `error`: why the last try did not work.

/** The layout that fits what is open: a file without a page has at most that of another one beside it. */
export function shownLayout({ layout, page, document, isNarrow }: WorkspaceState): Layout {
  if (!page || layout === 'text') return 'text';
  if (layout === 'page' && page === document) return 'page';
  return isNarrow ? 'text' : 'both';
}

/** Whether someone sees what a document gives: its output, or in the details of a command. Only then does it run. */
export function showsResult(state: WorkspaceState, session: DocumentSession): boolean {
  const { document, screen } = state;
  if (screen !== 'write') return false;
  // What is being opened has a page, going by its name. Asking only once that is known would take longer.
  const page = document?.state.get().phase === 'loading' && isSource(document.path) ? document : state.page;
  return (session === page && shownLayout({ ...state, page }) !== 'text') || (session === document && session.state.get().selected !== null);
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

function placeOf(state: WorkspaceState): Spot {
  if (state.isNarrow) return 'narrow';
  if (state.screen !== 'write') return 'elsewhere';
  return shownLayout(state) === 'text' ? 'text' : 'page';
}

/** The whole application, without its user interface. */
export class Workspace {
  readonly state = new Store<WorkspaceState>({
    expanded: new Set(),
    collapsed: new Set(),
    tabs: [],
    document: null,
    opening: null,
    page: null,
    selected: null,
    screen: 'write',
    isArriving: false,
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
  /** What the server says about the project. All that is shown of it comes from there. */
  readonly project: ProjectSync;
  readonly server: ServerControl;
  readonly library: TagLibrary;
  readonly headings = new Headings();
  readonly previews: PreviewQueue;
  /** Shows a suggestion on the page before it is chosen. */
  readonly draft: DraftRunner;
  /** Of all Racket files. */
  #code: string | null = null;
  #opening = 0;
  #answering = false;

  constructor(
    readonly api: Api,
    readonly settings = new Store<Settings>(DEFAULT_SETTINGS),
    readonly bookmarks = new Bookmarks(),
  ) {
    this.project = new ProjectSync(api);
    this.server = new ServerControl(api, this.activity);
    this.library = new TagLibrary(api);
    this.previews = new PreviewQueue(api);
    this.draft = new DraftRunner(this.previews);
    this.project.state.subscribe(() => { this.#follow(); });
    this.project.isConnected.subscribe(() => { this.#followServer(); });
    this.state.subscribe(() => { this.#look(); });
    let last: DocumentSession | null = null;
    this.state.subscribe(() => {
      const { document } = this.state.get();
      if (document === last) return;
      this.bookmark(last);
      last = document;
    });
  }

  /** Follows the project until aborted. */
  run(signal: AbortSignal): Promise<void> {
    return this.project.run(signal);
  }

  /** Tells the server what is shown, so that it sends that and no more. */
  #look(): void {
    const state = this.state.get();
    this.project.look({
      directories: ['', ...state.expanded],
      documents: state.tabs.map((tab): OpenDocument => ({ path: tab.path, target: tab.state.get().target, build: showsResult(state, tab) })),
    });
  }

  #followServer(): void {
    this.server.follow(this.project.state.get(), this.project.isConnected.get());
  }

  /** Shows what is new. */
  #follow(): void {
    const project = this.project.state.get();
    this.#followServer();
    const { isComplete: wasComplete } = this.library.state.get();
    this.library.follow(project);
    const { index, isComplete } = this.library.state.get();
    const { code = null } = project.server ?? {};
    if (code !== this.#code) this.draft.refresh();
    this.#code = code;
    const known = new Set(project.view.documents.map(({ path }) => path));
    // A file can be open before this is known, such as after a reload
    if (isComplete && !wasComplete) this.#askLikely(this.state.get().document);
    for (const tab of this.state.get().tabs) {
      tab.assume(index.setupFor(tab.path).commandChar);
      if (known.has(tab.path)) tab.follow(project.files.get(tab.path) ?? null, project.builds.get(tab.path));
    }
  }

  // ------------------------------------------------------------ documents

  /** Opens a file, at a place in it if given, after saving the current one. Stays put if that fails. */
  open(path: string, goal?: Goal | Place): Promise<void> {
    return this.#open(path, {}, goal);
  }

  /** `change`: what else changes with that, at once. */
  async #open(path: string, change: Partial<WorkspaceState>, goal?: Goal | Place): Promise<void> {
    const request = ++this.#opening;
    const { document: previous } = this.state.get();
    const isOther = previous?.path !== path;
    this.#turnTo({ ...change, selected: { path, kind: 'file' }, screen: 'write', opening: isOther ? path : null });
    if (isOther) {
      try {
        await saved(previous);
      } catch (error) {
        if (request === this.#opening) this.state.update({ opening: null });
        this.#showError(error);
        return;
      }
      if (request !== this.#opening) return; // another file was chosen meanwhile
      const known = this.state.get().tabs.find((tab) => tab.path === path);
      const document = known ?? this.#session(path);
      this.draft.reset();
      this.state.update({ tabs: known ? this.state.get().tabs : [...this.state.get().tabs, document], document, opening: null, notice: null });
      this.#show(document);
      if (!known) {
        await document.load();
        const place = this.bookmarks.positionIn(path, document.state.get().text);
        if (place !== null) document.goTo({ from: place, to: place });
      }
    }
    const { document } = this.state.get();
    if (document?.path !== path || request !== this.#opening) return;
    this.#show(document); // now it is known whether it has a page
    if (goal) {
      document.goTo(goal);
      if (this.state.get().layout === 'page') this.setLayout('both');
    }
  }

  #session(path: string): DocumentSession {
    const { index } = this.library.state.get();
    const session = new DocumentSession(path, this.api, {
      onBuilt: this.#onBuilt,
      onReloaded: () => { this.activity.add(`Loaded ${session.path}, which another program changed`); },
    }, index.setupFor(path).commandChar);
    session.state.subscribe(() => { this.#look(); });
    return session;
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
    this.#askLikely(document);
  }

  /** Suggestions should not have to wait for the network. */
  #askLikely(document: DocumentSession | null): void {
    if (!document?.state.get().buildable) return;
    void this.library.ask(this.library.state.get().index.tagsFor(document.path).slice(0, LIKELY_TAGS));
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
    for (const session of gone) session.close();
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

  /** Remembers where someone is in the text, for when they come back. */
  bookmark(document = this.state.get().document): void {
    const { server } = this.project.state.get();
    if (!document || !server) return;
    const { phase, text, goal } = document.state.get();
    if (phase === 'ready') this.bookmarks.put(server.project, document.path, text, document.cursor ?? goal?.from ?? startOf(text));
  }

  /** The file that someone was in last, unless it is gone. */
  async lastRoute(): Promise<Route | null> {
    this.state.update({ isArriving: true });
    try {
      const project = await this.project.state.until(({ server }) => server?.project ?? null);
      const path = this.bookmarks.lastIn(project);
      if (path === null) return null;
      await this.api.read(path);
      return { screen: 'write', path, layout: 'text' };
    } catch (error) {
      if (!isNotFound(error)) this.#showError(error);
      return null;
    } finally {
      this.state.update({ isArriving: false });
    }
  }

  /** Shows what an address says. */
  async go(route: Route): Promise<void> {
    switch (route.screen) {
      case 'write': {
        const { path, layout } = route;
        if (path === null) {
          this.#opening++; // what was being opened is not wanted any more
          this.draft.reset();
          this.#turnTo({ screen: 'write', document: null, opening: null, selected: null, layout });
          this.#setSideBar(true); // to choose a file
          return;
        }
        const isKnown = this.state.get().tabs.some((tab) => tab.path === path);
        const opened = this.#open(path, { layout });
        if (!isKnown) this.#reveal(path);
        return opened;
      }
      case 'tags':
        this.showTag(route.tag);
        return;
      case 'server':
        this.showScreen('server');
        return;
      default:
        return route satisfies never;
    }
  }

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
    this.draft.reset();
    this.#turnTo({ screen: 'tags', tag: id });
    if (id === null || !this.state.get().isNarrow) this.#setSideBar(true); // where the others are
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

  /** Unfolding one reads the project's own directory again, as unfolding a directory does. */
  toggleSection(section: Section): void {
    const collapsed = new Set(this.state.get().collapsed);
    if (collapsed.delete(section)) this.project.readAgain('');
    else collapsed.add(section);
    this.state.update({ collapsed });
  }

  toggleDirectory(path: string): void {
    const expanded = new Set(this.state.get().expanded);
    if (!expanded.delete(path)) expanded.add(path);
    this.state.update({ selected: { path, kind: 'directory' }, expanded });
  }

  select(selected: Selection): void {
    this.state.update({ selected });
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
    return this.#roleOf(output) === 'output' ? output : null;
  }

  #roleOf(path: string): Role | undefined {
    return this.project.state.get().directories.get(parentOf(path))?.get(nameOf(path));
  }

  async create({ path, text, stops }: NewEntry): Promise<void> {
    const isDone = await this.#answer(() => (text === null ? this.api.createDirectory(path) : this.#write(path, text)));
    if (!isDone) return;
    this.#reveal(path);
    if (text === null) this.select({ path, kind: 'directory' });
    else await this.open(path, { ...(stops.find(({ from, to }) => from === to) ?? { from: 0, to: 0 }), stops });
  }

  /** Makes a new file. */
  async #write(path: string, text: string): Promise<void> {
    await this.api.write(path, null, editBetween('', text));
  }

  async moveTo(to: string): Promise<void> {
    const { dialog } = this.state.get();
    if (dialog?.kind !== 'move') return;
    if (await this.#answer(() => this.#move(dialog.path, to))) this.#reveal(to);
  }

  async confirmDelete(): Promise<void> {
    const { dialog } = this.state.get();
    if (dialog?.kind !== 'delete') return;
    await this.#answer(() => this.#delete(dialog.path));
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
      this.#reveal(to);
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
          await this.#write(path, content ?? '');
        } catch (error) {
          if (isConflict(error)) continue; // taken
          throw error;
        }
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

  /** Forgets what Pollen saved and loads all Racket code again, for when a page looks wrong. The page then runs again. */
  async resetCache(): Promise<void> {
    await this.server.clean();
  }

  async resetAndRestart(): Promise<void> {
    if (await this.server.clean()) await this.restartServer();
  }

  /** Renders every page anew, also those that Pollen believes to be up to date. */
  async resetAndRender(): Promise<void> {
    if (await this.server.clean()) await this.server.render();
  }

  async restartServer(): Promise<void> {
    await this.server.restart();
  }

  /** Runs the page again, as it is in the editor, and in a new process, for when it does not show what it should. */
  async buildAgain(): Promise<void> {
    const { page } = this.state.get();
    if (!page) return;
    try {
      await page.save(); // if that fails, the editor says so
      await this.api.build(page.path);
    } catch (error) {
      this.#showError(error);
    }
  }

  #showError(error: unknown): void {
    this.state.update({ notice: messageOf(error) });
  }

  /** Opens the directories that a path is in. */
  #reveal(path: string): void {
    const { expanded, collapsed } = this.state.get();
    if (collapsed.size > 0) this.project.readAgain(''); // as in toggleSection
    this.state.update({ expanded: new Set([...expanded, ...ancestors(path)]), collapsed: new Set() });
  }
}

async function saved(document: DocumentSession | null): Promise<void> {
  if (document && !(await document.save())) {
    throw new Error(`${document.path} has changes that could not be saved.`);
  }
}
