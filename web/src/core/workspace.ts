import type { Entry } from '../protocol/messages';
import { ApiError, type Api } from './api';
import { DocumentSession, messageOf } from './document';
import { ancestors, isWithin, joinPath, movedPath } from './paths';
import { Store } from './store';

export interface WorkspaceState {
  /** Entries of every directory that has been opened, by path; "" is the root. */
  readonly directories: ReadonlyMap<string, readonly Entry[]>;
  readonly expanded: ReadonlySet<string>;
  readonly document: DocumentSession | null;
  /** The file or directory last clicked, which commands such as Delete are about. */
  readonly selected: { readonly path: string; readonly kind: Entry['kind'] } | null;
  readonly prompt: Prompt | null;
  /** Something the user should know, shown until dismissed. */
  readonly notice: Notice | null;
}

/** A question for a path. The user interface passes the reply to `answer`. */
export type Prompt = {
  readonly initial: string;
  /** Why the last reply did not work. */
  readonly error: string | null;
} & ({ readonly kind: 'newFile' | 'newDirectory' } | { readonly kind: 'move'; readonly from: string });

export type Notice =
  | { readonly kind: 'error'; readonly message: string }
  /** Can be undone. `reopen` is the file that was open, if it went too. */
  | { readonly kind: 'trashed'; readonly path: string; readonly trashPath: string; readonly reopen: string | null };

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

  constructor(readonly api: Api) {}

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
    const { notice } = this.state.get();
    this.state.update({ document, notice: notice?.kind === 'error' ? null : notice });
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
    if (from !== undefined) this.state.update({ prompt: { kind: 'move', from, initial: from, error: null } });
  }

  dismissPrompt(): void {
    this.state.update({ prompt: null });
  }

  /** Does what the prompt was for. If that fails, the prompt stays and says why. */
  async answer(path: string): Promise<void> {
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
    await this.#reveal(path);
    if (prompt.kind === 'newFile') await this.open(path);
    if (prompt.kind === 'newDirectory') this.state.update({ selected: { path, kind: 'directory' } });
  }

  async #move(from: string, to: string): Promise<void> {
    const { document } = this.state.get();
    const move = () => this.api.move(from, to);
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

  /** Moves what is selected to the trash. `restore` undoes it. */
  async trashSelected(): Promise<void> {
    const { document, selected } = this.state.get();
    if (!selected) return;
    const { path } = selected;
    const open = document && isWithin(document.path, path) ? document : null;
    try {
      await saved(open); // so that what comes back is complete
      const trashPath = await this.api.trash(path);
      open?.close();
      if (open === this.state.get().document) this.state.update({ document: null });
      this.state.update({ selected: null, notice: { kind: 'trashed', path, trashPath, reopen: open?.path ?? null } });
    } catch (error) {
      this.#showError(error);
    }
    await this.refresh();
  }

  async restore(): Promise<void> {
    const { notice } = this.state.get();
    if (notice?.kind !== 'trashed') return;
    const { path, trashPath, reopen } = notice;
    try {
      await this.api.move(trashPath, path);
    } catch (error) {
      this.#showError(`${path} is still in ${trashPath}: ${messageOf(error)}`);
      return;
    }
    this.state.update({ notice: null });
    await this.#reveal(path);
    if (reopen !== null && !this.state.get().document) await this.open(reopen);
  }

  #showError(error: unknown): void {
    this.state.update({ notice: { kind: 'error', message: messageOf(error) } });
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
