import type {
  Build, FileState, OpenDocument, Role, ServerState, Setup, SyncEvent, TagSummary,
} from '../protocol/messages';
import type { Api } from './api';
import { ConnectionError } from './errors';
import { Store } from './store';

/** What to follow. */
export interface View {
  readonly directories: readonly string[];
  readonly documents: readonly OpenDocument[];
}

/** What the server told of the project. It is as of one moment, and parts that did not change stay the same object. */
export interface ProjectState {
  /** What `directories`, `files` and `builds` are about. What they lack of it does not exist. */
  readonly view: View;
  /** Null until the first answer. */
  readonly server: ServerState | null;
  /** The entries of each directory, by their names. */
  readonly directories: ReadonlyMap<string, ReadonlyMap<string, Role>>;
  readonly setups: ReadonlyMap<string, Setup>;
  readonly tags: ReadonlyMap<string, TagSummary>;
  readonly files: ReadonlyMap<string, FileState>;
  readonly builds: ReadonlyMap<string, Build>;
  readonly problems: ReadonlyMap<string, string>;
}

const NOTHING: ProjectState = {
  view: { directories: [], documents: [] },
  server: null,
  directories: new Map(),
  setups: new Map(),
  tags: new Map(),
  files: new Map(),
  builds: new Map(),
  problems: new Map(),
};

type Changes<T> = Readonly<Record<string, T | null>>;

function merged<T>(known: ReadonlyMap<string, T>, changes: Changes<T> | undefined): ReadonlyMap<string, T> {
  if (!changes) return known;
  const all = new Map(known);
  for (const [key, value] of Object.entries(changes)) {
    if (value === null) all.delete(key);
    else all.set(key, value);
  }
  return all;
}

/** The state after an event. */
export function follow(state: ProjectState, event: SyncEvent, view: View): ProjectState {
  const before = event.complete ? NOTHING : state;
  const directories = event.directories && Object.fromEntries(Object.entries(event.directories).map(([path, entries]) =>
    [path, entries && merged(before.directories.get(path) ?? new Map<string, Role>(), entries)]));
  return {
    view,
    server: event.server ?? before.server,
    directories: merged(before.directories, directories),
    setups: merged(before.setups, event.setups),
    tags: merged(before.tags, event.tags),
    files: merged(before.files, event.files),
    builds: merged(before.builds, event.builds),
    problems: merged(before.problems, event.problems),
  };
}

/** The server gives a sign of life every 10 seconds. Mobile connections die without a word. */
const SILENCE = 25_000;
/** How long to wait before trying again, after so many failures in a row. The first is usually an accident. */
const PAUSES = [50, 250, 500, 1000, 2000, 4000];
/** How long the answer to an earlier question has to end by itself. */
const FAREWELL = 10_000;

/**
 * Knows what the server knows of the project, over any number of broken connections. There
 * is one request that never ends, on which the server sends what changes. It names the state
 * that we have, so that after a break only what we missed is sent.
 */
export class ProjectSync {
  readonly state = new Store<ProjectState>(NOTHING);
  /** Null until it is known. One break that is over at once does not count. */
  readonly isConnected = new Store<boolean | null>(null);
  readonly #client = Array.from({ length: 4 }, () => Math.random().toString(36).slice(2, 8)).join('');
  /** What to ask next. `opened`: directories that the server has yet to read again. */
  #question: { readonly view: View; readonly opened: readonly string[] } = { view: { directories: [''], documents: [] }, opened: [] };
  #token: string | null = null;
  /** In a row. */
  #failures = 0;
  /** Ends whatever the loop below waits for. */
  #interrupt: () => void = () => undefined;

  constructor(readonly api: Pick<Api, 'sync'>) {}

  /** Follows something else from now on. Directories that were not followed before are read again. */
  look(view: View): void {
    const { view: before, opened } = this.#question;
    if (JSON.stringify(view) === JSON.stringify(before)) return;
    const added = view.directories.filter((path) => !before.directories.includes(path));
    this.#ask(view, [...opened, ...added]);
  }

  /** Lets the server read a directory again, for what other programs changed in it. */
  readAgain(directory: string): void {
    const { view, opened } = this.#question;
    this.#ask(view, [...opened, directory]);
  }

  #ask(view: View, opened: readonly string[]): void {
    this.#question = { view, opened: [...new Set(opened)] };
    this.#interrupt();
  }

  /** Tries at once, for when there may be a connection again. */
  retry(): void {
    if (this.isConnected.get() !== true) this.#interrupt();
  }

  /** Until aborted. */
  async run(signal: AbortSignal): Promise<void> {
    const isOver = () => signal.aborted;
    signal.addEventListener('abort', () => { this.#interrupt(); });
    while (!isOver()) {
      const isBroken = !(await this.#listen(signal));
      if (isOver()) return;
      if (!isBroken) continue;
      if (++this.#failures > 1) this.isConnected.set(false);
      await this.#pause(PAUSES[Math.min(this.#failures, PAUSES.length) - 1]);
    }
  }

  /** Reads one answer. False if it broke off, true if it is time to ask anew. */
  async #listen(signal: AbortSignal): Promise<boolean> {
    let question = this.#question;
    const { view, opened } = question;
    const request = new AbortController();
    const events = this.api
      .sync({
        client: this.#client, have: this.#token, directories: [...view.directories], opened: [...opened], documents: [...view.documents],
      }, request.signal)[Symbol.asyncIterator]();
    for (;;) {
      const next = events.next();
      const isInterrupted = this.#pause(SILENCE);
      const result = await Promise.race([next, isInterrupted.then((is) => (is ? 'interrupted' : 'silent'))]).catch((error: unknown) => {
        if (error instanceof ConnectionError || request.signal.aborted) return 'broken';
        console.error(error); // a bug, which trying again may get around
        return 'broken';
      });
      if (result === 'interrupted' && !signal.aborted) {
        // Breaking it off would also break the connection, and a new one takes time.
        // The server ends it when it gets the next question. What still comes is not
        // needed: the next answer starts from the state that we have now.
        void drain(next, events, request);
        return true;
      }
      if (typeof result === 'string' || result.done) {
        next.catch(() => undefined);
        request.abort();
        return false;
      }
      this.#interrupt(); // the pause, which is not over
      if (result.value) {
        this.#token = result.value.token;
        // This has what was in them. Whoever opened one since then waits for the next answer.
        if (this.#question === question) this.#question = question = { view, opened: [] };
        this.state.set(follow(this.state.get(), result.value, view));
      }
      this.#failures = 0;
      this.isConnected.set(true);
      if (question !== this.#question) {
        void drain(events.next(), events, request);
        return true;
      }
    }
  }

  /** True if it was interrupted. */
  #pause(time = 0): Promise<boolean> {
    return new Promise((resolve) => {
      const timer = setTimeout(() => { resolve(false); }, time);
      this.#interrupt = () => {
        clearTimeout(timer);
        resolve(true);
      };
    });
  }
}

async function drain(
  next: Promise<IteratorResult<unknown>>, events: AsyncIterator<unknown>, request: AbortController,
): Promise<void> {
  const timer = setTimeout(() => { request.abort(); }, FAREWELL);
  try {
    while (!(await next).done) next = events.next();
  } catch {
    // It was aborted, or the connection broke
  }
  clearTimeout(timer);
}
