import type { Build, DocumentPreviewParams, FileReadResult, FileState, FinishedBuild } from '../protocol/messages';
import type { Api } from './api';
import { ConnectionError, isConflict, isNotFound, messageOf } from './errors';
import { commandFrom, DEFAULT_COMMAND_CHAR, parse, type Command } from './parser';
import { outputKind, type OutputKind } from './paths';
import { applyChange, difference, editBetween, spanOf, type Change, type Place, type Span } from './positions';
import { Store } from './store';
import { runningTrace, traceOf, type Trace } from './trace';

const AUTOSAVE_DELAY = 800;
/** After a save that got no answer. The first sign of a connection also makes it try again. */
const RETRY_DELAY = 3000;

export type SaveState =
  | { readonly kind: 'saved' | 'unsaved' | 'saving' }
  /** Someone else changed or removed the file. Nothing is written until the user decides. */
  | { readonly kind: 'conflict'; readonly message: string }
  | { readonly kind: 'failed'; readonly message: string; readonly isOffline: boolean };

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
  readonly goal: Goal | null;
}

export interface Goal extends Span {
  /** Where one goes with Tab from there, in a file that was just made. */
  readonly stops?: readonly Span[];
}

export interface Preview {
  /** The text that it was made of. */
  readonly source: string;
  readonly output: string;
  readonly kind: OutputKind;
  /** What is in it, if it can only be shown as text. Null if it is not text either. */
  readonly text: string | null;
  /** Another one each time the output was rendered again. */
  readonly version: string;
}

/** What a session has to tell. */
export interface DocumentEvents {
  /** It ran, and this is what came of it. */
  onBuilt?(document: DocumentSession, trace: Trace): void;
  /** Another program changed it. */
  onReloaded?(document: DocumentSession): void;
}

let nextId = 0;

/**
 * One open file. Edits are saved shortly after typing stops, as the difference to what is on
 * disk. The server then runs it, if it is a Pollen document, and `follow` hears of that.
 */
export class DocumentSession {
  /** Stays the same when the file is renamed. */
  readonly id = nextId++;
  readonly state: Store<DocumentState>;
  /** Where the cursor is, or was when the text was last shown. Null if it never was. Not in the state, since nothing shows it. */
  cursor: number | null = null;
  #version: string | null = null;
  /** What is on disk at that version. */
  #disk = '';
  /** The same, as the editor shows it. Null when that is to be replaced whatever it is. */
  #savedText: string | null = '';
  #lineBreak = '\n';
  /** What was sent, but may not have arrived. */
  readonly #sent = new Set<string>();
  #saveTimer: ReturnType<typeof setTimeout> | undefined;
  #saving: Promise<boolean> | null = null;
  /** The file as the server last saw it. Undefined if it did not say, null if there was none. */
  #seen: FileState | null | undefined;
  /** The one of these that we caught up with. */
  #known: string | null | undefined;
  #isCatchingUp = false;
  #build: Build | null = null;
  /** One that does not count anymore, until there is a new one. */
  #outdated: Build | null = null;
  /** What `onBuilt` was last told of. */
  #told = '';
  #closed = false;

  constructor(
    path: string,
    readonly api: Pick<Api, 'read' | 'write'>,
    readonly events: DocumentEvents = {},
    commandChar = DEFAULT_COMMAND_CHAR,
  ) {
    this.state = new Store<DocumentState>({
      path,
      phase: 'loading',
      message: null,
      text: '',
      save: { kind: 'saved' },
      buildable: false,
      commandChar,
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

  // ------------------------------------------------------------ reading

  /** Reads the file from disk, dropping any unsaved edits. */
  async load(): Promise<void> {
    clearTimeout(this.#saveTimer);
    try {
      const { content, version, buildable } = await this.api.read(this.path);
      if (this.#closed) return;
      this.#show(content ?? '', version, buildable);
    } catch (error) {
      if (this.#closed) return;
      this.state.update({ phase: 'failed', message: messageOf(error) });
      if (error instanceof ConnectionError) this.#known = undefined; // the next news is another chance
    }
    void this.#catchUp();
  }

  /** What is on disk, or null if the file is gone. */
  async #readIfThere(known: string | null = null): Promise<FileReadResult | null> {
    try {
      return await this.api.read(this.path, known);
    } catch (error) {
      if (isNotFound(error)) return null;
      throw error;
    }
  }

  /** Remembers what is on disk. */
  #learn(content: string, version: string | null): void {
    this.#version = version;
    this.#disk = content;
    this.#sent.clear();
  }

  /** Puts what was read in the editor. */
  #show(content: string, version: string, buildable: boolean): void {
    this.#learn(content, version);
    this.#lineBreak = content.includes('\r\n') ? '\r\n' : '\n';
    const text = asShown(content);
    this.#savedText = text;
    const selected = this.#selectedAfter(text);
    this.state.update({ phase: 'ready', message: null, text, selected, save: { kind: 'saved' }, buildable });
    this.#showBuild();
  }

  /** What the server says about this file: as it is on disk, and what became of it. Undefined if it does not say. */
  follow(file: FileState | null | undefined, build: Build | undefined): void {
    this.#seen = file;
    if (build && build !== this.#build && build !== this.#outdated) {
      this.#build = build;
      this.#showBuild();
    }
    const { save } = this.state.get();
    if (save.kind === 'failed' && save.isOffline) void this.save();
    void this.#catchUp();
  }

  /**
   * Loads what another program changed. Edits are never dropped: if there are any,
   * saving them reports the conflict.
   */
  async #catchUp(): Promise<void> {
    if (this.#isCatchingUp) return;
    this.#isCatchingUp = true;
    while (await this.#catchUpOnce());
    this.#isCatchingUp = false;
  }

  /** True if there may be more. */
  async #catchUpOnce(): Promise<boolean> {
    while (this.#saving) await this.#saving;
    const isBusy = () => this.#closed || this.isDirty() || this.#saving !== null;
    const seen = this.#seen;
    const { path } = this;
    if (seen === undefined || this.#known === (seen?.stamp ?? null) || isBusy()) return false;
    const { phase, save } = this.state.get();
    if (phase === 'loading') return false; // `load` calls this again
    this.#known = seen?.stamp ?? null;
    if (phase === 'failed') {
      await this.load();
      return this.state.get().phase === 'ready';
    }
    const settle = () => { if (save.kind !== 'saved') this.state.update({ save: { kind: 'saved' } }); };
    if (seen?.version === this.#version) {
      settle(); // it may have been gone for a while
      return true;
    }
    try {
      // The server may have looked before our last save, so this can turn out to be nothing
      const disk = await this.#readIfThere(this.#version);
      if (path !== this.path || isBusy()) return true;
      if (!disk) {
        this.state.update({ save: { kind: 'conflict', message: `${path} was deleted or moved` } });
      } else if (disk.content === null) {
        settle();
      } else {
        this.#show(disk.content, disk.version, disk.buildable);
        this.events.onReloaded?.(this);
      }
      return true;
    } catch {
      this.#known = undefined;
      return false;
    }
  }

  /** What starts a command, going by the settings of the project. Once this ran, that is known better. */
  assume(commandChar: string): void {
    const { trace, commandChar: now } = this.state.get();
    if (!trace && commandChar !== now) this.state.update({ commandChar });
  }

  // ------------------------------------------------------------ editing

  edit(text: string): void {
    const { phase, save } = this.state.get();
    if (phase !== 'ready' || text === this.state.get().text) return;
    this.state.update({ text, selected: this.#selectedAfter(text) });
    if (save.kind === 'conflict') return;
    if (save.kind !== 'saving') this.state.update({ save: { kind: 'unsaved' } });
    this.#saveIn(AUTOSAVE_DELAY);
  }

  change(change: Change): void {
    this.edit(applyChange(this.state.get().text, change));
  }

  /** Shows the details of the command that starts at `position`. */
  select(position: number | null): void {
    this.state.update({ selected: position });
  }

  goTo(goal: Goal | Place): void {
    this.state.update({ goal: 'line' in goal ? spanOf(this.state.get().text, goal) : { ...goal } });
  }

  #selectedAfter(text: string): number | null {
    const { selected, text: before } = this.state.get();
    const change = selected === null ? null : difference(before, text);
    if (selected === null || !change || selected < change.from) return selected;
    if (selected >= change.to) return selected + change.insert.length - (change.to - change.from);
    return selected === change.from ? selected : null; // it was replaced
  }

  // ------------------------------------------------------------ saving

  isDirty(): boolean {
    return this.state.get().phase === 'ready' && this.state.get().text !== this.#savedText;
  }

  #asSaved(text: string): string {
    return text.replaceAll('\n', this.#lineBreak);
  }

  /** How a text differs from what is on disk. */
  changesTo(text: string): Pick<DocumentPreviewParams, 'baseVersion' | 'edit'> {
    return { baseVersion: this.#version, edit: editBetween(this.#disk, this.#asSaved(text)) };
  }

  #saveIn(delay: number): void {
    clearTimeout(this.#saveTimer);
    this.#saveTimer = setTimeout(() => void this.save(), delay);
  }

  /** Resolves to true once everything typed so far is on disk. */
  save(): Promise<boolean> {
    clearTimeout(this.#saveTimer);
    this.#saving ??= this.#saveUntilClean().finally(() => {
      this.#saving = null;
      void this.#catchUp();
    });
    return this.#saving;
  }

  async #saveUntilClean(): Promise<boolean> {
    const { save } = this.state.get();
    if (!this.isDirty()) {
      if (save.kind === 'unsaved' || save.kind === 'failed') this.state.update({ save: { kind: 'saved' } });
      return true;
    }
    if (save.kind === 'conflict') return false;
    while (this.isDirty()) {
      const { text } = this.state.get();
      this.state.update({ save: { kind: 'saving' } });
      try {
        await this.#write(this.#asSaved(text));
        this.#savedText = text;
        this.#showBuild();
      } catch (error) {
        const isOffline = error instanceof ConnectionError;
        const message = messageOf(error);
        this.state.update({ save: isConflict(error) ? { kind: 'conflict', message } : { kind: 'failed', message, isOffline } });
        if (isOffline && !this.#closed) this.#saveIn(RETRY_DELAY);
        return false;
      }
    }
    clearTimeout(this.#saveTimer);
    this.state.update({ save: { kind: 'saved' } });
    return true;
  }

  async #write(content: string): Promise<void> {
    this.#sent.add(content);
    try {
      const { version } = await this.api.write(this.path, this.#version, editBetween(this.#disk, content));
      this.#learn(content, version);
    } catch (error) {
      if (!isConflict(error)) throw error;
      // Perhaps the other program was this one: a save arrived, and only its answer was lost
      const disk = await this.#readIfThere();
      if (disk?.content == null || !this.#sent.has(disk.content)) throw error;
      this.#learn(disk.content, disk.version);
      if (disk.content !== content) await this.#write(content);
    }
  }

  /** Settles a conflict by replacing what is on disk with the editor's text. */
  async keepMine(): Promise<boolean> {
    try {
      const disk = await this.#readIfThere();
      this.#learn(disk?.content ?? '', disk?.version ?? null);
    } catch (error) {
      this.state.update({ save: { kind: 'conflict', message: messageOf(error) } });
      return false;
    }
    this.#savedText = null;
    this.state.update({ save: { kind: 'unsaved' } });
    return this.save();
  }

  /**
   * Runs `move`, which gives the file another path, and follows it there. What
   * is typed meanwhile is saved afterwards, to the new path.
   */
  async relocate(path: string, move: () => Promise<void>): Promise<void> {
    while (this.#saving) await this.#saving;
    const moving = move().then(() => {
      this.#seen = undefined;
      this.#known = undefined;
      this.#forgetBuild();
      // The new name can make it a Pollen document, or no longer one
      this.state.update({ path, trace: null, preview: null, targets: [], target: null });
    });
    this.#saving = moving
      .then(() => true, () => true) // if it failed, the old path is still right
      .then(() => this.#saveUntilClean())
      .finally(() => (this.#saving = null));
    await moving;
    if (this.state.get().phase !== 'ready') return this.load();
    const { buildable } = await this.api.read(path, this.#version).catch(() => this.state.get());
    this.state.update({ buildable });
    await this.#saving;
  }

  // ------------------------------------------------------------ what became of it

  /** Renders a poly source to another of its targets. */
  setTarget(target: string): void {
    this.#forgetBuild();
    this.state.update({ target, trace: null, preview: null });
  }

  #forgetBuild(): void {
    this.#outdated = this.#build ?? this.#outdated;
    this.#build = null;
  }

  #showBuild(): void {
    const build = this.#build;
    const { phase } = this.state.get();
    if (!build || phase !== 'ready' || this.#closed) return;
    if (build.status === 'running') {
      if (this.#savedText !== null) this.state.update({ trace: runningTrace(this.#savedText) });
      return;
    }
    // Otherwise it is of a text that we do not have, or not anymore, and another build follows
    if (build.version !== this.#version || this.#savedText === null) return;
    const trace = traceOf(this.#savedText, build);
    const { commandChar, targets } = build;
    this.state.update({ trace, commandChar, targets });
    void this.#showOutput(build, trace.text).then(() => {
      const outcome = JSON.stringify([build.version, build.output, build.error]);
      if (build !== this.#build || outcome === this.#told) return;
      this.#told = outcome;
      this.events.onBuilt?.(this, trace);
    });
  }

  async #showOutput(build: FinishedBuild, source: string): Promise<void> {
    if (!build.output) return;
    const { path: output, version } = build.output;
    if (this.state.get().preview?.version === version) return;
    const kind = outputKind(output);
    const text = kind === 'text' ? await this.#textOf(output) : null;
    if (build === this.#build && !this.#closed) this.state.update({ preview: { source, output, kind, text, version } });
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
  }
}

function asShown(content: string): string {
  return content.replace(/\r\n?/g, '\n');
}

/** The trace, if it is of the text in the editor and not of an earlier version. */
export function currentTrace({ text, trace }: Pick<DocumentState, 'text' | 'trace'>): Trace | null {
  return trace?.text === text ? trace : null;
}

/** The command whose details are shown. */
export function selectedCommand({ text, commandChar, selected }: Pick<DocumentState, 'text' | 'commandChar' | 'selected'>): Command | undefined {
  return selected === null ? undefined : commandFrom(parse(text, commandChar), selected);
}
