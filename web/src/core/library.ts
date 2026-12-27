import type { GivenValue, TagDetails, TagsUsesParams, Use, UsedValue } from '../protocol/messages';
import type { Api } from './api';
import { Listing } from './listing';
import { Store } from './store';
import type { ProjectState } from './sync';
import { TagIndex } from './tags';

export interface LibraryState {
  /** Whether the server has read the whole project. */
  readonly isComplete: boolean;
  readonly index: TagIndex;
  /** Of the tags that were asked for, by id. While newer ones are on their way, the last. */
  readonly details: ReadonlyMap<string, TagDetails>;
}

/** Something that the server knows about a tag. */
export interface Question {
  readonly id: string;
  /** For the values of an argument that contain what was typed. Without it, for the details. */
  readonly about?: { readonly argument: string; readonly typed: string };
}

interface Batch {
  readonly ids: Set<string>;
  answer: Promise<void>;
}

const MOST_ANSWERS = 500;

/** The tags of the project. All are known by name, and the details of those that were asked for. */
export class TagLibrary {
  readonly state = new Store<LibraryState>({ isComplete: false, index: new TagIndex(), details: new Map() });
  /** The last question about the details of each tag. */
  readonly #asked = new Map<string, { readonly version: string; readonly batch: Batch }>();
  #tags: ProjectState['tags'] | null = null;
  #setups: ProjectState['setups'] | null = null;
  /** To ask for all details at once that are needed at the same time. */
  #batch: Batch | null = null;
  readonly #values = new Map<string, readonly UsedValue[]>();

  constructor(readonly api: Pick<Api, 'tags' | 'uses' | 'given' | 'values'>) {}

  follow({ server, tags, setups }: ProjectState): void {
    const isComplete = server?.indexing === false;
    if (tags === this.#tags && setups === this.#setups) {
      if (isComplete !== this.state.get().isComplete) this.state.update({ isComplete });
      return;
    }
    this.#tags = tags;
    this.#setups = setups;
    this.state.update({ isComplete, index: new TagIndex(tags, setups) });
  }

  /** The uses of a tag. `only`: those with a form, or that gave a value to an argument. `known`: the first few, if we have them. */
  usesOf(id: string, only: TagsUsesParams['only'], known?: readonly Use[]): Listing<Use> {
    return new Listing((skip, take) => this.api.uses(id, only, skip, take), known);
  }

  /** All values that an argument of a tag was given. */
  givenTo(id: string, argument: string): Listing<GivenValue> {
    return new Listing((skip, take) => this.api.given(id, argument, skip, take));
  }

  /** Those values that were asked for before. */
  valuesOf(id: string, argument: string, typed: string): readonly UsedValue[] | undefined {
    return this.#values.get(this.#keyOf(id, argument, typed));
  }

  /** Gets what is not known yet, or not anymore. Never fails: what cannot be had now can be asked for again. */
  async ask(questions: readonly Question[]): Promise<void> {
    await Promise.all(questions.map(({ id, about }) => (about ? this.#askValues(id, about.argument, about.typed) : this.#askDetails(id))));
  }

  async #askValues(id: string, argument: string, typed: string): Promise<void> {
    if (this.valuesOf(id, argument, typed)) return;
    const key = this.#keyOf(id, argument, typed);
    try {
      const values = await this.api.values(id, argument, typed);
      if (this.#values.size >= MOST_ANSWERS) this.#values.clear();
      this.#values.set(key, values);
    } catch {
      // There are still the most common ones
    }
  }

  #keyOf(id: string, argument: string, typed: string): string {
    return JSON.stringify([id, this.#versionOf(id), argument, typed]);
  }

  #versionOf(id: string): string | undefined {
    return this.state.get().index.byId(id)?.version;
  }

  #askDetails(id: string): Promise<void> {
    const version = this.#versionOf(id);
    if (version === undefined) return Promise.resolve();
    const known = this.#asked.get(id);
    if (known?.version === version) return known.batch.answer;
    if (!this.#batch) {
      const batch: Batch = { ids: new Set(), answer: Promise.resolve() };
      batch.answer = batch.answer.then(() => this.#send(batch));
      this.#batch = batch;
    }
    this.#batch.ids.add(id);
    this.#asked.set(id, { version, batch: this.#batch });
    return this.#batch.answer;
  }

  async #send(batch: Batch): Promise<void> {
    this.#batch = null;
    // Answers can overtake each other
    const isLatest = (id: string) => this.#asked.get(id)?.batch === batch;
    try {
      const found = Object.entries(await this.api.tags([...batch.ids])).filter(([id]) => isLatest(id));
      this.state.update({ details: new Map([...this.state.get().details, ...found]) });
    } catch {
      for (const id of [...batch.ids].filter(isLatest)) this.#asked.delete(id);
    }
  }
}
