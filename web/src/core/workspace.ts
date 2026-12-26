import type { Entry } from '../protocol/messages';
import type { Api } from './api';
import { DocumentSession, messageOf } from './document';
import { Store } from './store';

export interface WorkspaceState {
  /** Entries of every directory that has been opened, by path; "" is the root. */
  readonly directories: ReadonlyMap<string, readonly Entry[]>;
  readonly expanded: ReadonlySet<string>;
  readonly document: DocumentSession | null;
  /** Something the user should know, shown until dismissed. */
  readonly notice: string | null;
}

/** The whole application, without its user interface. */
export class Workspace {
  readonly state = new Store<WorkspaceState>({
    directories: new Map(),
    expanded: new Set(),
    document: null,
    notice: null,
  });
  #opening = 0;

  constructor(readonly api: Api) {}

  /** Opens a file after saving the current one. Stays put if that fails. */
  async open(path: string): Promise<void> {
    const request = ++this.#opening;
    const previous = this.state.get().document;
    if (previous?.path === path) return;
    if (previous && !(await previous.save())) {
      this.state.update({ notice: `${previous.path} has changes that could not be saved.` });
      return;
    }
    if (request !== this.#opening) return; // another file was chosen meanwhile
    previous?.close();
    const document = new DocumentSession(path, this.api);
    this.state.update({ document, notice: null });
    await document.load();
  }

  async toggleDirectory(path: string): Promise<void> {
    const expanded = new Set(this.state.get().expanded);
    if (expanded.delete(path)) {
      this.state.update({ expanded });
      return;
    }
    await this.#fetch([path]);
    if (this.state.get().directories.has(path)) {
      this.state.update({ expanded: new Set(this.state.get().expanded).add(path) });
    }
  }

  /** Lists the project root and every expanded directory again. */
  refresh(): Promise<void> {
    return this.#fetch(['', ...this.state.get().expanded]);
  }

  dismissNotice(): void {
    this.state.update({ notice: null });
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
          this.state.update({ notice: messageOf(error) });
        }
      }),
    );
  }
}

function isInteresting({ name, kind }: Entry): boolean {
  return !name.startsWith('.') && !(kind === 'directory' && name === 'compiled');
}

function sortEntries(entries: readonly Entry[]): Entry[] {
  const rank = (entry: Entry) => (entry.kind === 'directory' ? 0 : 1);
  return [...entries].sort((a, b) => rank(a) - rank(b) || a.name.localeCompare(b.name));
}

export function joinPath(directory: string, name: string): string {
  return directory === '' ? name : `${directory}/${name}`;
}
