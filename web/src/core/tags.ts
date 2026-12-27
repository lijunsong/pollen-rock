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
  readonly #byName = new Map<string, Tag[]>();

  constructor(
    tags: ReadonlyMap<string, TagSummary> = new Map(),
    /** By the directory of their pollen.rkt. */
    readonly setups: ReadonlyMap<string, Setup> = new Map(),
  ) {
    this.tags = [...tags].map(([id, tag]) => ({ ...tag, id })).sort((a, b) => b.uses - a.uses || (a.name < b.name ? -1 : 1));
    this.#byId = new Map(this.tags.map((tag) => [tag.id, tag]));
    for (const tag of this.tags) {
      const others = this.#byName.get(tag.name);
      if (others) others.push(tag);
      else this.#byName.set(tag.name, [tag]);
    }
  }

  byId(id: string): Tag | undefined {
    return this.#byId.get(id);
  }

  /** What a name means in a file. */
  lookUp(name: string, path: string): Tag | undefined {
    const home = this.#homeOf(path);
    const isHere = ({ scopes }: Tag) => home !== null && scopes.includes(home);
    return this.#byName.get(name)?.find(isHere) ?? this.#byId.get(`#${name}`);
  }

  /** Which tag a name stands for in a file, even if nothing else is known about it. */
  idFor(name: string, path: string): string {
    return this.lookUp(name, path)?.id ?? `#${name}`;
  }

  /** The tags that a file can use. */
  tagsFor(path: string): Tag[] {
    return this.tags.filter((tag) => this.lookUp(tag.name, path) === tag);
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
