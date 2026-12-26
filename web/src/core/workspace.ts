import type { ChangedEvent, Entry } from '../protocol/messages';
import { ApiError, type Api } from './api';
import { DocumentSession, messageOf } from './document';
import { affects, ancestors, isWithin, joinPath, movedPath, outputOf } from './paths';
import { DEFAULT_SETTINGS, type Settings } from './settings';
import { Store } from './store';

const RECONNECT_DELAY = 2000;

export interface WorkspaceState {
  /** Entries of every directory that has been opened, by path; "" is the root. */
  readonly directories: ReadonlyMap<string, readonly Entry[]>;
  readonly expanded: ReadonlySet<string>;
  readonly document: DocumentSession | null;
  /** The file or directory last clicked, which commands such as Delete are about. */
  readonly selected: { readonly path: string; readonly kind: Entry['kind'] } | null;
  readonly prompt: Prompt | null;
  /** Something the user should know, shown until dismissed. */
  readonly notice: string | null;
}

/** A question for the user. The user interface passes the reply to `answer`. */
export type Prompt = {
  /** Why the last reply did not work. */
  readonly error: string | null;
} & (
  | { readonly kind: 'newFile' | 'newDirectory'; readonly initial: string }
  | { readonly kind: 'move'; readonly from: string; readonly initial: string; readonly output: string | null }
  | { readonly kind: 'delete'; readonly path: string; readonly entry: Entry['kind']; readonly output: string | null }
); // `output`: the rendered file that will be deleted too

/** The whole application, without its user interface. */
export class Workspace {
  readonly state = new Store<WorkspaceState>({
    directories: new Map(),
    expanded: new Set(),
    document: null,
    selected: null,
    prompt: null,
    notice: null,
  });
  #opening = 0;
  #answering = false;

  constructor(
    readonly api: Api,
    readonly settings = new Store<Settings>(DEFAULT_SETTINGS),
  ) {}

  /** Opens a file after saving the current one. Stays put if that fails. */
  async open(path: string): Promise<void> {
    const request = ++this.#opening;
    this.state.update({ selected: { path, kind: 'file' } });
    const previous = this.state.get().document;
    if (previous?.path === path) return;
    try {
      await saved(previous);
    } catch (error) {
      this.#showError(error);
      return;
    }
    if (request !== this.#opening) return; // another file was chosen meanwhile
    previous?.close();
    const document = new DocumentSession(path, this.api);
    this.state.update({ document, notice: null });
    await document.load();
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

  /** Lists the project root and every expanded directory again. */
  refresh(): Promise<void> {
    return this.#fetch(['', ...this.state.get().expanded]);
  }

  /** Follows changes that other programs make to the project, until aborted. */
  async watch(signal: AbortSignal): Promise<void> {
    while (!signal.aborted) {
      try {
        for await (const event of this.api.watch(signal)) {
          if (event.type === 'changed') {
            await this.#follow(event);
          } else {
            // Changes from here on are reported; look for those from before
            await Promise.all([this.refresh(), this.state.get().document?.sync()]);
          }
        }
      } catch {
        // The server stopped, or we were told to. Anything else the user does
        // will say so if the server is still gone.
      }
      await new Promise((resolve) => setTimeout(resolve, RECONNECT_DELAY));
    }
  }

  async #follow({ added, removed, modified }: ChangedEvent): Promise<void> {
    if (added.length + removed.length > 0) await this.refresh();
    const { document } = this.state.get();
    if (!document) return;
    const paths = [...added, ...removed, ...modified];
    const isNew = paths.includes(document.path) && (await document.sync());
    // Unsaved changes will be built once they are saved
    if (!isNew && !document.isDirty() && paths.some((path) => affects(path, document.path))) void document.build();
  }

  dismissNotice(): void {
    this.state.update({ notice: null });
  }

  /** Asks for the path of something new, next to or inside what is selected. */
  askForNew(kind: 'newFile' | 'newDirectory'): void {
    const { selected } = this.state.get();
    const directory = selected?.kind === 'directory' ? selected.path : ancestors(selected?.path ?? '').at(-1);
    this.state.update({ prompt: { kind, initial: joinPath(directory ?? '', ''), error: null } });
  }

  /** Asks where to move what is selected. */
  askForMove(): void {
    const from = this.state.get().selected?.path;
    if (from === undefined) return;
    this.state.update({ prompt: { kind: 'move', from, initial: from, output: this.#doomedOutput(from), error: null } });
  }

  /** Asks whether to delete what is selected. */
  askForDelete(): void {
    const { selected } = this.state.get();
    if (!selected) return;
    const { path, kind: entry } = selected;
    this.state.update({ prompt: { kind: 'delete', path, entry, output: this.#doomedOutput(path), error: null } });
  }

  /** The file that will be deleted together with a source, if there is one. */
  #doomedOutput(source: string): string | null {
    const output = outputOf(source);
    if (output === null || !this.settings.get().deleteOutput) return null;
    const directory = ancestors(output).at(-1) ?? '';
    const entries = this.state.get().directories.get(directory) ?? [];
    return entries.some(({ name }) => joinPath(directory, name) === output) ? output : null;
  }

  dismissPrompt(): void {
    this.state.update({ prompt: null });
  }

  /**
   * Does what the prompt was for, given a path if it asked for one. If that
   * fails, the prompt stays and says why.
   */
  async answer(path = ''): Promise<void> {
    const { prompt } = this.state.get();
    if (!prompt || this.#answering) return;
    this.#answering = true;
    try {
      switch (prompt.kind) {
        case 'newFile':
          await this.api.write(path, initialText(path), null);
          break;
        case 'newDirectory':
          await this.api.createDirectory(path);
          break;
        case 'move':
          await this.#move(prompt.from, path);
          break;
        case 'delete':
          await this.#delete(prompt.path);
          break;
        default:
          prompt satisfies never;
      }
      this.state.update({ prompt: null });
    } catch (error) {
      this.state.update({ prompt: { ...prompt, error: messageOf(error) } });
      return;
    } finally {
      this.#answering = false;
    }
    if (prompt.kind === 'delete') return this.refresh();
    await this.#reveal(path);
    if (prompt.kind === 'newFile') await this.open(path);
    if (prompt.kind === 'newDirectory') this.state.update({ selected: { path, kind: 'directory' } });
  }

  async #move(from: string, to: string): Promise<void> {
    const { document } = this.state.get();
    const move = () => this.api.move(from, to, this.settings.get().deleteOutput);
    if (document && isWithin(document.path, from)) {
      await saved(document);
      await document.relocate(movedPath(document.path, from, to), move);
    } else {
      await move();
    }
    const { expanded, selected } = this.state.get();
    this.state.update({
      expanded: new Set([...expanded].map((path) => movedPath(path, from, to))),
      selected: selected && { ...selected, path: movedPath(selected.path, from, to) },
    });
  }

  async #delete(path: string): Promise<void> {
    await this.api.delete(path, this.settings.get().deleteOutput);
    const { document, selected } = this.state.get();
    if (document && isWithin(document.path, path)) {
      document.close();
      this.state.update({ document: null });
    }
    if (selected && isWithin(selected.path, path)) this.state.update({ selected: null });
  }

  #showError(error: unknown): void {
    this.state.update({ notice: messageOf(error) });
  }

  /** Refreshes the tree with the directories that a path is in open. */
  async #reveal(path: string): Promise<void> {
    this.state.update({ expanded: new Set([...this.state.get().expanded, ...ancestors(path)]) });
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
          if (path !== '' && error instanceof ApiError && error.code === 'not_found') this.#forget(path);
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

/** Pollen documents do not run without their first line. */
function initialText(path: string): string {
  return /\.(pm|pmd|pp|ptree)$/.test(path) ? '#lang pollen\n\n' : '';
}

function isInteresting({ name, kind }: Entry): boolean {
  return !name.startsWith('.') && !(kind === 'directory' && name === 'compiled');
}

function sortEntries(entries: readonly Entry[]): Entry[] {
  const rank = (entry: Entry) => (entry.kind === 'directory' ? 0 : 1);
  return [...entries].sort((a, b) => rank(a) - rank(b) || a.name.localeCompare(b.name));
}
