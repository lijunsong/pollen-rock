import type { Setup, TagSummary } from '../protocol/messages';
import { DEFAULT_COMMAND_CHAR } from './parser';
import { ancestors, isWithin, outputsOf } from './paths';

export interface Tag extends Readonly<TagSummary> {
  readonly id: string;
}

/** Of Pollen, for what a project does not set. */
const DEFAULT_SETUP: Setup = { commandChar: DEFAULT_COMMAND_CHAR, polyTargets: ['html'] };

/** Which tags there are, what names mean in a file, and the settings that apply to it. */
export class TagIndex {
  /** The most used first. */
  readonly tags: readonly Tag[];
  readonly #byId: ReadonlyMap<string, Tag>;
  readonly #byScope = new Map<string, Map<string, Tag>>();
  #visible?: { home: string | null; tags: readonly Tag[] };

  constructor(
    tags: ReadonlyMap<string, TagSummary> = new Map(),
    /** By the directory of their pollen.rkt. */
    readonly setups: ReadonlyMap<string, Setup> = new Map(),
  ) {
    this.tags = [...tags].map(([id, tag]) => ({ ...tag, id })).sort((a, b) => b.uses - a.uses || (a.name < b.name ? -1 : 1));
    this.#byId = new Map(this.tags.map((tag) => [tag.id, tag]));
    for (const tag of this.tags) {
      for (const scope of tag.scopes) {
        const names = this.#byScope.get(scope) ?? new Map<string, Tag>();
        if (!names.has(tag.name)) names.set(tag.name, tag);
        this.#byScope.set(scope, names);
      }
    }
  }

  byId(id: string): Tag | undefined {
    return this.#byId.get(id);
  }

  /** What a name means in a file. */
  lookUp(name: string, path: string): Tag | undefined {
    return this.#resolve(name, this.#homeOf(path));
  }

  #resolve(name: string, home: string | null): Tag | undefined {
    return (home === null ? undefined : this.#byScope.get(home)?.get(name)) ?? this.#byId.get(`#${name}`);
  }

  /** Which tag a name stands for in a file, even if nothing else is known about it. */
  idFor(name: string, path: string): string {
    return this.lookUp(name, path)?.id ?? `#${name}`;
  }

  /** The tags that a file can use. */
  tagsFor(path: string): readonly Tag[] {
    const home = this.#homeOf(path);
    if (this.#visible?.home !== home) {
      this.#visible = { home, tags: this.tags.filter((tag) => this.#resolve(tag.name, home) === tag) };
    }
    return this.#visible.tags;
  }

  /** The directories in which a tag can be used, and all that are in them. */
  scopeOf({ scopes }: Tag): string[] {
    return scopes.filter((scope) => !scopes.some((other) => other !== scope && (other === '' || isWithin(scope, other))));
  }

  /** The settings that apply to a file, which need not exist. */
  setupFor(path: string): Setup {
    return this.setups.get(this.#homeOf(path) ?? '') ?? DEFAULT_SETUP;
  }

  outputsOf(path: string): string[] {
    return outputsOf(path, this.setupFor(path).polyTargets);
  }

  /** The directory of the pollen.rkt that Pollen uses for a file: the closest one above it. */
  #homeOf(path: string): string | null {
    return ['', ...ancestors(path)].findLast((directory) => this.setups.has(directory)) ?? null;
  }
}
