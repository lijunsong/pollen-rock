import type { FileReadResult } from '../protocol/messages';
import type { Api } from './api';
import { isConflict, isNotFound, messageOf } from './errors';
import { commandFrom, DEFAULT_COMMAND_CHAR, parse, type Command } from './parser';
import { outputKind, type OutputKind } from './paths';
import { applyChange, difference, type Change, type Span } from './positions';
import { Store } from './store';
import { TraceBuilder, type Trace } from './trace';

const AUTOSAVE_DELAY = 800;
const TRACE_REFRESH_DELAY = 30;

export type SaveState =
  | { readonly kind: 'saved' | 'unsaved' | 'saving' }
  /** Someone else changed or removed the file. Nothing is written until the user decides. */
  | { readonly kind: 'conflict' | 'failed'; readonly message: string };

export interface DocumentState {
  readonly path: string;
  readonly phase: 'loading' | 'ready' | 'failed';
  /** Why loading failed. */
  readonly message: string | null;
  /** The text in the editor. Line breaks are always "\n". */
  readonly text: string;
  readonly save: SaveState;
  /** Whether this is a Pollen document, which can be run and previewed. */
  readonly buildable: boolean;
  readonly commandChar: string;
  /** The poly-targets of a poly source. Empty for others. */
  readonly targets: readonly string[];
  /** The one that is rendered. Null for the first. */
  readonly target: string | null;
  readonly trace: Trace | null;
  readonly preview: Preview | null;
  /** Where the command whose details are shown starts. It moves along when text before it changes. */
  readonly selected: number | null;
  /** Where the cursor should go. A new object each time, even for the same place. */
  readonly goal: Span | null;
}

export interface Preview {
  readonly output: string;
  readonly kind: OutputKind;
  /** What is in it, if it can only be shown as text. Null if it is not text either. */
  readonly text: string | null;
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
  /** What we know to be on disk. Null when that is to be replaced whatever it is. */
  #savedText: string | null = '';
  #lineBreak = '\n';
  #saveTimer: ReturnType<typeof setTimeout> | undefined;
  #saving: Promise<boolean> | null = null;
  #build: AbortController | null = null;
  #closed = false;
  #revision = 0;

  constructor(
    path: string,
    readonly api: Api,
    /** Called after each build that was not replaced by a later one. */
    readonly onBuilt: (document: DocumentSession, trace: Trace) => void = () => undefined,
  ) {
    this.state = new Store<DocumentState>({
      path,
      phase: 'loading',
      message: null,
      text: '',
      save: { kind: 'saved' },
      buildable: false,
      commandChar: DEFAULT_COMMAND_CHAR,
      targets: [],
      target: null,
      trace: null,
      preview: null,
      selected: null,
      goal: null,
    });
  }

  get path(): string {
    return this.state.get().path;
  }

  /** Reads the file from disk, dropping any unsaved edits. */
  async load(): Promise<void> {
    clearTimeout(this.#saveTimer);
    try {
      const result = await this.api.read(this.path);
      if (this.#closed) return;
      this.#show(result);
    } catch (error) {
      if (!this.#closed) this.state.update({ phase: 'failed', message: messageOf(error) });
    }
  }

  /** What is on disk, or null if the file is gone. */
  async #readIfThere(): Promise<FileReadResult | null> {
    try {
      return await this.api.read(this.path);
    } catch (error) {
      if (isNotFound(error)) return null;
      throw error;
    }
  }

  /** Puts what was read in the editor, and builds it. */
  #show({ content, version, buildable }: FileReadResult): void {
    this.#version = version;
    this.#lineBreak = content.includes('\r\n') ? '\r\n' : '\n';
    const text = content.replace(/\r\n?/g, '\n');
    this.#savedText = text;
    const selected = this.#selectedAfter(text);
    this.state.update({ phase: 'ready', message: null, text, selected, save: { kind: 'saved' }, buildable });
    void this.build();
  }

  /**
   * Catches up with the disk after another program may have changed the file.
   * Edits are never dropped: if there are any, saving them reports the conflict.
   * Resolves to true if there was something new, which is then also built.
   */
  async sync(): Promise<boolean> {
    while (this.#saving) await this.#saving;
    if (this.state.get().phase === 'failed') {
      await this.load();
      return this.state.get().phase === 'ready';
    }
    const busy = () => this.#closed || this.isDirty() || this.#saving !== null || this.state.get().phase !== 'ready';
    if (busy()) return false;
    const { path } = this;
    let disk: FileReadResult | null;
    try {
      disk = await this.#readIfThere();
    } catch {
      return false; // it will be tried again
    }
    if (busy() || path !== this.path) return false;
    if (!disk) {
      this.state.update({ save: { kind: 'conflict', message: `${path} was deleted or moved` } });
      return false;
    }
    if (disk.version === this.#version) {
      // It may have been gone for a while. After our own saves there is nothing to say.
      if (this.state.get().save.kind !== 'saved') this.state.update({ save: { kind: 'saved' } });
      return false;
    }
    this.#show(disk);
    return true;
  }

  edit(text: string): void {
    const { phase, save } = this.state.get();
    if (phase !== 'ready' || text === this.state.get().text) return;
    this.state.update({ text, selected: this.#selectedAfter(text) });
    if (save.kind === 'conflict') return;
    if (save.kind !== 'saving') this.state.update({ save: { kind: 'unsaved' } });
    clearTimeout(this.#saveTimer);
    this.#saveTimer = setTimeout(() => void this.save(), AUTOSAVE_DELAY);
  }

  change(change: Change): void {
    this.edit(applyChange(this.state.get().text, change));
  }

  /** Shows the details of the command that starts at `position`. */
  select(position: number | null): void {
    this.state.update({ selected: position });
  }

  goTo({ from, to }: Span): void {
    this.state.update({ goal: { from, to } });
  }

  #selectedAfter(text: string): number | null {
    const { selected, text: before } = this.state.get();
    const change = selected === null ? null : difference(before, text);
    if (selected === null || !change || selected < change.from) return selected;
    if (selected >= change.to) return selected + change.insert.length - (change.to - change.from);
    return selected === change.from ? selected : null; // it was replaced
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
    if (!this.isDirty()) return true;
    if (this.state.get().save.kind === 'conflict') return false;
    while (this.isDirty()) {
      const { text } = this.state.get();
      this.state.update({ save: { kind: 'saving' } });
      try {
        const content = text.replaceAll('\n', this.#lineBreak);
        this.#version = (await this.api.write(this.path, content, this.#version)).version;
        this.#savedText = text;
      } catch (error) {
        const kind = isConflict(error) ? 'conflict' : 'failed';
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
    this.state.update({ buildable, trace: null, preview: null, targets: [], target: null });
    await this.#saving;
    void this.build();
  }

  /** Renders a poly source to another of its targets. */
  setTarget(target: string): void {
    this.state.update({ target, trace: null, preview: null });
    void this.build();
  }

  /** Settles a conflict by replacing what is on disk with the editor's text. */
  async keepMine(): Promise<boolean> {
    try {
      this.#version = (await this.#readIfThere())?.version ?? null;
    } catch (error) {
      this.state.update({ save: { kind: 'conflict', message: messageOf(error) } });
      return false;
    }
    this.#savedText = null;
    this.state.update({ save: { kind: 'unsaved' } });
    return this.save();
  }

  /** Runs the saved document, replacing a build that is still going. */
  async build(): Promise<void> {
    this.#build?.abort();
    const text = this.#savedText;
    if (!this.state.get().buildable || this.#closed || text === null) return;
    const controller = new AbortController();
    this.#build = controller;
    const current = () => !controller.signal.aborted;

    const version = this.#version;
    const builder = new TraceBuilder(text);
    this.state.update({ trace: builder.snapshot() });
    let refresh: ReturnType<typeof setTimeout> | undefined;
    const publish = () => {
      clearTimeout(refresh);
      refresh = undefined;
      if (current()) this.state.update({ trace: builder.snapshot() });
    };

    try {
      for await (const event of this.api.build(this.path, this.state.get().target, controller.signal)) {
        if (!current()) return;
        if (event.type === 'started' && event.version !== version) {
          builder.fail('document', 'The file was changed by another program.');
          break;
        }
        builder.add(event);
        if (event.type === 'config') this.state.update({ commandChar: event.commandChar, targets: event.targets });
        if (event.type === 'preview') {
          const kind = outputKind(event.output);
          const text = kind === 'text' ? await this.#textOf(event.output) : null;
          if (!current()) return;
          this.state.update({ preview: { output: event.output, kind, text, revision: ++this.#revision } });
        }
        // Documents can make thousands of calls; don't redraw for each.
        refresh ??= setTimeout(publish, TRACE_REFRESH_DELAY);
      }
    } catch (error) {
      if (current()) builder.fail('connection', messageOf(error));
    }
    publish();
    if (current()) this.onBuilt(this, builder.snapshot());
  }

  async #textOf(output: string): Promise<string | null> {
    try {
      return (await this.api.read(output)).content;
    } catch {
      return null; // an e-book, for example
    }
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

/** The command whose details are shown. */
export function selectedCommand({ text, commandChar, selected }: Pick<DocumentState, 'text' | 'commandChar' | 'selected'>): Command | undefined {
  return selected === null ? undefined : commandFrom(parse(text, commandChar), selected);
}
