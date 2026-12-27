import type { ChangedEvent } from '../protocol/messages';
import type { Api } from './api';
import { isNotFound, messageOf } from './errors';
import { mayHaveTags } from './paths';
import { DEFAULT_SETUP, setupIn, setupOf } from './setup';
import { Store } from './store';
import { analyse, TagIndex, type SourceFacts } from './tags';

export type LibraryState =
  | { readonly kind: 'loading'; readonly index: TagIndex }
  | { readonly kind: 'ready'; readonly index: TagIndex }
  | { readonly kind: 'failed'; readonly index: TagIndex; readonly message: string };

/** Reading more changed files than this one by one takes longer than reading all at once. */
const FEW = 20;

/** Every source of the project, and the index of tags made from them. */
export class TagLibrary {
  readonly state = new Store<LibraryState>({ kind: 'loading', index: new TagIndex(new Map()) });
  readonly #contents = new Map<string, string>();
  /** What was found in each file, to look only at those that change. */
  #facts = new Map<string, { readonly content: string; readonly facts: SourceFacts }>();

  constructor(readonly api: Pick<Api, 'sources' | 'read'>) {}

  async load(): Promise<void> {
    try {
      const { files } = await this.api.sources();
      this.#contents.clear();
      for (const { path, content } of files) this.#contents.set(path, content);
      this.#index();
    } catch (error) {
      this.state.set({ kind: 'failed', index: this.state.get().index, message: messageOf(error) });
    }
  }

  /** The text of a source, as it is on disk. */
  textOf(path: string): string | undefined {
    return this.#contents.get(path);
  }

  get paths(): string[] {
    return [...this.#contents.keys()];
  }

  async follow({ added, removed, modified }: Pick<ChangedEvent, 'added' | 'removed' | 'modified'>): Promise<void> {
    const changed = [...added, ...modified].filter(mayHaveTags);
    const gone = removed.filter(mayHaveTags);
    if (changed.length + gone.length === 0) return;
    if (changed.length > FEW) return this.load();
    for (const path of gone) this.#contents.delete(path);
    await Promise.all(changed.map(async (path) => {
      try {
        this.#contents.set(path, (await this.api.read(path)).content);
      } catch (error) {
        // Gone again, or not text. Otherwise keep what we have.
        if (isNotFound(error)) this.#contents.delete(path);
      }
    }));
    this.#index();
  }

  #index(): void {
    const before = this.#facts;
    this.#facts = new Map();
    const chars = new Map<string | null, string>();
    let isNew = this.state.get().kind !== 'ready' || before.size !== this.#contents.size;
    for (const [path, content] of this.#contents) {
      const setup = setupOf(path, (candidate) => this.#contents.has(candidate));
      const commandChar = chars.get(setup)
        ?? (setup === null ? DEFAULT_SETUP : setupIn(this.#contents.get(setup) ?? '')).commandChar;
      chars.set(setup, commandChar);
      let known = before.get(path);
      if (known?.content !== content || known.facts.commandChar !== commandChar) {
        known = { content, facts: analyse(path, content, commandChar) };
        isNew = true;
      }
      this.#facts.set(path, known);
    }
    if (!isNew) return; // whoever shows the index would do all their work again
    const facts = new Map([...this.#facts].map(([path, known]) => [path, known.facts]));
    this.state.set({ kind: 'ready', index: new TagIndex(facts) });
  }
}
