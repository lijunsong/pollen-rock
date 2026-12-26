import { ApiError, type Api } from './api';
import { DEFAULT_COMMAND_CHAR } from './parser';
import { Store } from './store';
import { TraceBuilder, type Trace } from './trace';

const AUTOSAVE_DELAY = 800;
const TRACE_REFRESH_DELAY = 30;

export type SaveState =
  | { readonly kind: 'saved' | 'unsaved' | 'saving' }
  /** Someone else changed the file. Nothing is written until the user decides. */
  | { readonly kind: 'conflict' | 'failed'; readonly message: string };

export interface DocumentState {
  readonly path: string;
  readonly phase: 'loading' | 'ready' | 'failed';
  /** Why loading failed. */
  readonly message: string | null;
  /** The text in the editor. Line breaks are always "\n". */
  readonly text: string;
  /** Goes up when text was replaced by what is on disk, not by typing. */
  readonly loads: number;
  readonly save: SaveState;
  /** Whether this is a Pollen document, which can be run and previewed. */
  readonly buildable: boolean;
  readonly commandChar: string;
  readonly trace: Trace | null;
  readonly preview: Preview | null;
}

export interface Preview {
  readonly output: string;
  /** Goes up each time the output was rendered again. */
  readonly revision: number;
}

let nextId = 0;

/**
 * One open file: edits are saved shortly after typing stops, and each save of a
 * Pollen document is followed by a build.
 */
export class DocumentSession {
  /** Stays the same when the file is renamed. */
  readonly id = nextId++;
  readonly state: Store<DocumentState>;
  #version: string | null = null;
  #savedText = '';
  #lineBreak = '\n';
  #saveTimer: ReturnType<typeof setTimeout> | undefined;
  #saving: Promise<boolean> | null = null;
  #build: AbortController | null = null;
  #closed = false;

  constructor(
    path: string,
    readonly api: Api,
  ) {
    this.state = new Store<DocumentState>({
      path,
      phase: 'loading',
      message: null,
      text: '',
      loads: 0,
      save: { kind: 'saved' },
      buildable: false,
      commandChar: DEFAULT_COMMAND_CHAR,
      trace: null,
      preview: null,
    });
  }

  get path(): string {
    return this.state.get().path;
  }

  /** Reads the file from disk, dropping any unsaved edits. */
  async load(): Promise<void> {
    clearTimeout(this.#saveTimer);
    try {
      const { content, version, buildable } = await this.api.read(this.path);
      if (this.#closed) return;
      this.#version = version;
      this.#lineBreak = content.includes('\r\n') ? '\r\n' : '\n';
      this.#savedText = content.replace(/\r\n?/g, '\n');
      this.state.update({
        phase: 'ready',
        message: null,
        text: this.#savedText,
        loads: this.state.get().loads + 1,
        save: { kind: 'saved' },
        buildable,
      });
    } catch (error) {
      if (!this.#closed) this.state.update({ phase: 'failed', message: messageOf(error) });
      return;
    }
    void this.build();
  }

  edit(text: string): void {
    const { phase, save } = this.state.get();
    if (phase !== 'ready' || text === this.state.get().text) return;
    this.state.update({ text });
    if (save.kind === 'conflict') return;
    if (save.kind !== 'saving') this.state.update({ save: { kind: 'unsaved' } });
    clearTimeout(this.#saveTimer);
    this.#saveTimer = setTimeout(() => void this.save(), AUTOSAVE_DELAY);
  }

  isDirty(): boolean {
    return this.state.get().phase === 'ready' && this.state.get().text !== this.#savedText;
  }

  /** Resolves to true once everything typed so far is on disk. */
  save(): Promise<boolean> {
    clearTimeout(this.#saveTimer);
    this.#saving ??= this.#saveUntilClean().finally(() => (this.#saving = null));
    return this.#saving;
  }

  async #saveUntilClean(): Promise<boolean> {
    if (this.state.get().save.kind === 'conflict') return false;
    if (!this.isDirty()) return true;
    while (this.isDirty()) {
      const { text } = this.state.get();
      this.state.update({ save: { kind: 'saving' } });
      try {
        const content = text.replaceAll('\n', this.#lineBreak);
        this.#version = (await this.api.write(this.path, content, this.#version)).version;
        this.#savedText = text;
      } catch (error) {
        const kind = error instanceof ApiError && error.code === 'conflict' ? 'conflict' : 'failed';
        this.state.update({ save: { kind, message: messageOf(error) } });
        return false;
      }
    }
    clearTimeout(this.#saveTimer);
    this.state.update({ save: { kind: 'saved' } });
    void this.build();
    return true;
  }

  /**
   * Runs `move`, which gives the file another path, and follows it there. What
   * is typed meanwhile is saved afterwards, to the new path.
   */
  async relocate(path: string, move: () => Promise<void>): Promise<void> {
    while (this.#saving) await this.#saving;
    const moving = move().then(() => { this.state.update({ path }); });
    this.#saving = moving
      .then(() => true, () => true) // if it failed, the old path is still right
      .then(() => this.#saveUntilClean())
      .finally(() => (this.#saving = null));
    await moving;
    if (this.state.get().phase !== 'ready') return this.load();
    // The new name can make it a Pollen document, or no longer one
    const { buildable } = await this.api.read(path).catch(() => this.state.get());
    this.state.update({ buildable, trace: null, preview: null });
    await this.#saving;
    void this.build();
  }

  /** Settles a conflict by replacing what is on disk with the editor's text. */
  async keepMine(): Promise<boolean> {
    try {
      const { version } = await this.api.read(this.path);
      this.#version = version;
    } catch (error) {
      if (!(error instanceof ApiError && error.code === 'not_found')) {
        this.state.update({ save: { kind: 'conflict', message: messageOf(error) } });
        return false;
      }
      this.#version = null;
    }
    this.state.update({ save: { kind: 'unsaved' } });
    return this.save();
  }

  /** Runs the saved document, replacing a build that is still going. */
  async build(): Promise<void> {
    this.#build?.abort();
    if (!this.state.get().buildable || this.#closed) return;
    const controller = new AbortController();
    this.#build = controller;
    const current = () => !controller.signal.aborted;

    const version = this.#version;
    const builder = new TraceBuilder(this.#savedText);
    this.state.update({ trace: builder.snapshot() });
    let refresh: ReturnType<typeof setTimeout> | undefined;
    const publish = () => {
      clearTimeout(refresh);
      refresh = undefined;
      if (current()) this.state.update({ trace: builder.snapshot() });
    };

    try {
      for await (const event of this.api.build(this.path, controller.signal)) {
        if (!current()) return;
        if (event.type === 'started' && event.version !== version) {
          builder.fail('document', 'The file was changed by another program.');
          break;
        }
        builder.add(event);
        if (event.type === 'config') this.state.update({ commandChar: event.commandChar });
        if (event.type === 'preview') {
          const revision = (this.state.get().preview?.revision ?? 0) + 1;
          this.state.update({ preview: { output: event.output, revision } });
        }
        // Documents can make thousands of calls; don't redraw for each.
        refresh ??= setTimeout(publish, TRACE_REFRESH_DELAY);
      }
    } catch (error) {
      if (current()) builder.fail('connection', messageOf(error));
    }
    publish();
  }

  close(): void {
    this.#closed = true;
    clearTimeout(this.#saveTimer);
    this.#build?.abort();
  }
}

/** The trace, if it is of the text in the editor and not of an earlier version. */
export function currentTrace({ text, trace }: Pick<DocumentState, 'text' | 'trace'>): Trace | null {
  return trace?.text === text ? trace : null;
}

export function messageOf(error: unknown): string {
  if (error instanceof ApiError) return error.message;
  if (error instanceof TypeError) return 'Cannot reach the server. Is pollen-rock still running?';
  return error instanceof Error ? error.message : String(error);
}
