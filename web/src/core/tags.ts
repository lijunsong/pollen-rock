import { argumentsOf, namesOf, type Argument, type Param } from './args';
import { dialectOf, hasCommands } from './languages';
import { allCommands, expressions, parse, type Node } from './parser';
import { ancestors, isDefaultTemplate, isPage, isSource, isTemplateFor, isWithin, outputOf, outputsOf, parentOf } from './paths';
import { lineAt, read, type Span } from './positions';
import { DEFAULT_SETUP, SETUP_FILE, setupIn, setupOf, type Setup } from './setup';

/** Where a tag function is written, and what can be told from that without running it. */
export interface Definition {
  readonly name: string;
  readonly path: string;
  /** Of the name. */
  readonly span: Span;
  readonly line: number;
  readonly params: readonly Param[];
  /** The comment right above it. */
  readonly note: string | null;
  readonly source: string;
}

export interface Use {
  readonly path: string;
  readonly from: number;
  /** The whole command, as written. */
  readonly source: string;
  readonly args: readonly UsedArgument[];
}

interface UsedArgument extends Pick<Argument, 'keyword' | 'kind'> {
  readonly source: string;
}

/** Uses that give the same arguments, whatever their values. */
export interface Form {
  readonly key: string;
  readonly uses: readonly Use[];
  /** One of average length. */
  readonly example: Use;
}

export interface Tag {
  readonly id: string;
  readonly name: string;
  /** Null for plain HTML, for which Pollen needs no function. */
  readonly definition: Definition | null;
  readonly uses: readonly Use[];
  /** The most common first. */
  readonly forms: readonly Form[];
}

class IndexedTag implements Tag {
  #forms: readonly Form[] | undefined;

  constructor(
    readonly id: string,
    readonly name: string,
    readonly definition: Definition | null,
    readonly uses: readonly Use[],
  ) {}

  /** Found when needed: the index is made anew after each save, and few tags are looked at. */
  get forms(): readonly Form[] {
    return (this.#forms ??= formsOf(this.uses));
  }
}

/** What one file says, whatever the others do. */
export interface SourceFacts {
  readonly path: string;
  readonly commandChar: string;
  readonly definitions: readonly Definition[];
  readonly requires: readonly string[];
  readonly uses: readonly (Use & { readonly name: string })[];
  /** The templates it names in its metas, as the files that Pollen reads: without ".p". */
  readonly templates: readonly string[];
  /** Only of a pollen.rkt. */
  readonly setup: Setup | null;
}

export function analyse(path: string, content: string, commandChar: string): SourceFacts {
  const text = content.replace(/\r\n?/g, '\n');
  const nothing: SourceFacts = { path, commandChar, definitions: [], requires: [], uses: [], templates: [], setup: null };
  if (path.endsWith('.rkt')) {
    const forms = expressions(text);
    return {
      ...nothing,
      definitions: definitionsIn(path, text, forms),
      requires: requiresIn(path, text, forms),
      setup: isSetup(path) ? setupIn(text) : null,
    };
  }
  if (!hasCommands(dialectOf(path, text))) return nothing;
  const { nodes } = parse(text, commandChar);
  const uses = allCommands(nodes).flatMap((command) => {
    const name = command.head && text.slice(command.head.from, command.head.to);
    if (!name || !/^[^\s()[\]{}"'`,;#|\d][^\s()[\]{}"'`,;|]*$/.test(name)) return []; // Racket code
    if (!command.datums && !command.body) return []; // a variable
    const args = argumentsOf(text, command).map(({ keyword, kind, span }) => ({
      keyword, kind, source: text.slice(span.from, span.to),
    }));
    return [{ name, path, from: command.from, source: text.slice(command.from, command.to), args }];
  });
  return { ...nothing, uses, templates: templatesIn(path, text, nodes) };
}

function isSetup(path: string): boolean {
  return path === SETUP_FILE || path.endsWith(`/${SETUP_FILE}`);
}

/** Those given to ◊(define-meta template "a.html") or ◊define-meta[template]{a.html}, or a list for poly targets. */
function templatesIn(path: string, text: string, nodes: readonly Node[]): string[] {
  return nodes.flatMap((node) => {
    const source = read(text, node);
    if (node.kind !== 'command' || !/^.\(?define-meta[\s[]+template[\s\]]/u.test(source)) return [];
    const names = node.body ? [read(text, node.body.content).trim()] : [...source.matchAll(/"([^"\n]+)"/g)].map(([, name]) => name ?? '');
    return names.flatMap((name) => resolvePath(parentOf(path), name) ?? []).map(templateFile);
  });
}

/** The template that Pollen reads, for itself or its source: "t.html" for "t.html.p". */
function templateFile(path: string): string {
  return outputOf(path) ?? path;
}

function definitionsIn(path: string, text: string, forms: readonly Span[]): Definition[] {
  return forms.flatMap((form) => {
    const [keyword, target, value] = expressions(text, form);
    if (!keyword || !target) return [];
    const kind = read(text, keyword);
    if (!/^define(?!-(?:syntax|values|meta|struct|runtime))/.test(kind)) return [];
    let name = target;
    let params: Param[] = [{ kind: 'rest', name: 'elements', optional: true }];
    if (read(text, target).startsWith('(')) {
      const [first, ...rest] = expressions(text, target);
      if (!first) return [];
      name = first;
      // Pollen's own form hands over attributes and elements, whatever was given
      if (kind !== 'define-tag-function') params = paramsIn(text, rest);
    } else if (!kind.includes('tag') && !(value && /tag-function|^\((?:lambda|λ|curry)/.test(read(text, value)))) {
      return []; // a constant
    }
    return [{
      name: read(text, name),
      path,
      span: name,
      line: lineAt(text, name.from),
      params,
      note: commentAbove(text, form.from),
      source: read(text, form),
    }];
  });
}

function paramsIn(text: string, items: readonly Span[]): Param[] {
  const params: Param[] = [];
  let keyword: string | null = null;
  let isRest = false;
  for (const item of items) {
    const source = read(text, item);
    if (source === '.') {
      isRest = true;
    } else if (source.startsWith('#:')) {
      keyword = source;
    } else {
      const optional = /^[([]/.test(source);
      const [inner] = optional ? expressions(text, item) : [item];
      const kind = isRest ? 'rest' : keyword === null ? 'positional' : 'keyword';
      params.push({ kind, name: keyword ?? (inner ? read(text, inner) : source), optional: optional || isRest });
      keyword = null;
    }
  }
  return params;
}

function commentAbove(text: string, position: number): string | null {
  const comment: string[] = [];
  let end = text.lastIndexOf('\n', position - 1);
  while (position > 0 && end >= 0) {
    const start = end === 0 ? 0 : text.lastIndexOf('\n', end - 1) + 1;
    const words = /^\s*;+\s*(.*)$/.exec(text.slice(start, end))?.[1];
    if (words === undefined) break;
    comment.unshift(words);
    end = start - 1;
  }
  return comment.join(' ').trim() || null;
}

function requiresIn(path: string, text: string, forms: readonly Span[]): string[] {
  return forms
    .map((form) => read(text, form))
    .filter((source) => /^\(require\s/.test(source))
    .flatMap((source) => [...source.matchAll(/"([^"\n]+\.rkt)"/g)])
    .flatMap(([, relative]) => resolvePath(parentOf(path), relative ?? '') ?? []);
}

function resolvePath(directory: string, relative: string): string | null {
  const names = directory === '' ? [] : directory.split('/');
  for (const name of relative.split('/')) {
    if (name === '..') {
      if (names.pop() === undefined) return null; // outside of the project
    } else if (name !== '.') {
      names.push(name);
    }
  }
  return names.join('/');
}

/** The tags of a whole project: where each is defined, and every way it was used. */
export class TagIndex {
  /** The most used first. */
  readonly tags: readonly Tag[];
  readonly #sources: ReadonlyMap<string, SourceFacts>;
  readonly #visible = new Map<string | null, ReadonlyMap<string, Definition>>();
  readonly #byId: ReadonlyMap<string, Tag>;
  readonly #templates: ReadonlySet<string>;
  #directoriesWithSources: ReadonlySet<string> | undefined;

  constructor(sources: ReadonlyMap<string, SourceFacts>) {
    this.#sources = sources;
    this.#templates = new Set([...sources.values()].flatMap(({ templates }) => templates));
    const found = new Map<string, { name: string; definition: Definition | null; uses: Use[] }>();
    for (const { path, uses } of sources.values()) {
      const definitions = this.#visibleFrom(path);
      for (const use of uses) {
        const definition = definitions.get(use.name) ?? null;
        if (!definition && !isElementName(use.name)) continue;
        const id = idOf(use.name, definition);
        const tag = found.get(id) ?? { name: use.name, definition, uses: [] };
        if (tag.uses.push(use) === 1) found.set(id, tag);
      }
    }
    // Tags that were not used yet, but no helpers: those do not take text
    for (const definition of [...sources.values()].flatMap(({ definitions }) => definitions)) {
      const id = idOf(definition.name, definition);
      const isMeant = /^\(define-tag/.test(definition.source) || definition.params.some(({ kind }) => kind === 'rest');
      if (!isMeant || found.has(id) || definition.name === 'root' || this.scopeOf(definition).length === 0) continue;
      found.set(id, { name: definition.name, definition, uses: [] });
    }
    this.tags = [...found]
      .map(([id, { name, definition, uses }]) => new IndexedTag(id, name, definition, uses))
      .sort((a, b) => b.uses.length - a.uses.length || a.name.localeCompare(b.name));
    this.#byId = new Map(this.tags.map((tag) => [tag.id, tag]));
  }

  byId(id: string): Tag | undefined {
    return this.#byId.get(id);
  }

  /** Which tag a name stands for in a file, even if nothing else is known about it. */
  idFor(name: string, path: string): string {
    return idOf(name, this.#visibleFrom(path).get(name) ?? null);
  }

  /** Whether the project has a function of this name for a file. */
  isDefined(name: string, path: string): boolean {
    return this.#visibleFrom(path).has(name);
  }

  /** What a name means in a file. */
  lookUp(name: string, path: string): Tag | undefined {
    return this.#byId.get(this.idFor(name, path));
  }

  /** The tags that a file can use. */
  tagsFor(path: string): Tag[] {
    const definitions = this.#visibleFrom(path);
    return this.tags.filter(({ name, definition }) => (definitions.get(name) ?? null) === definition);
  }

  /**
   * Whether a change to `path` can change how `document` is rendered, as far as
   * the code tells: files that it reads while it runs are not known.
   */
  affects(path: string, document: string): boolean {
    const setup = this.#setupOf(document);
    const isItsTemplate = this.#sources.get(document)?.templates.includes(templateFile(path)) ?? false;
    return isItsTemplate || isTemplateFor(path, document) || (setup !== null && this.#reachable(setup).includes(path));
  }

  /** The settings that apply to a file, which need not exist. */
  setupFor(path: string): Setup {
    return this.#sources.get(this.#setupOf(path) ?? '')?.setup ?? DEFAULT_SETUP;
  }

  outputsOf(path: string): string[] {
    return outputsOf(path, this.setupFor(path).polyTargets);
  }

  /** Whether a file is a template, by its name or because a source names it. */
  isTemplate(path: string): boolean {
    return isDefaultTemplate(path) || this.#templates.has(templateFile(path));
  }

  /** Whether Pollen makes something of a file by itself. It uses templates only for others. */
  isRendered(path: string): boolean {
    return isSource(path) && !this.isTemplate(path);
  }

  /** The directories with sources that are rendered in them, at any depth. */
  get directoriesWithSources(): ReadonlySet<string> {
    return (this.#directoriesWithSources ??= new Set([...this.#sources.keys()].filter((path) => this.isRendered(path)).flatMap(ancestors)));
  }

  /** A page to show a tag in: `preferred`, or any that can use it. */
  pageFor(tag: Tag, preferred: string | undefined): string | undefined {
    if (preferred !== undefined && isPage(preferred)) return preferred;
    const pages = [...this.#sources.keys()].filter((path) => isPage(path) && this.lookUp(tag.name, path)?.id === tag.id);
    // Rather markup, where any result works
    return pages.find((path) => path.endsWith('.pm')) ?? pages[0];
  }

  /** The directories a definition is available in; "" is the whole project. */
  scopeOf({ path }: Definition): string[] {
    const directories = [...this.#sources.keys()]
      .filter((setup) => isSetup(setup) && this.#reachable(setup).includes(path))
      .map(parentOf);
    return directories.filter((directory) => !directories.some((other) =>
      other !== directory && (other === '' || isWithin(directory, other))));
  }

  #setupOf(path: string): string | null {
    return setupOf(path, (setup) => this.#sources.has(setup));
  }

  #visibleFrom(path: string): ReadonlyMap<string, Definition> {
    const setup = this.#setupOf(path);
    const known = this.#visible.get(setup);
    if (known) return known;
    const visible = new Map<string, Definition>();
    for (const file of setup === null ? [] : this.#reachable(setup)) {
      for (const definition of this.#sources.get(file)?.definitions ?? []) {
        if (!visible.has(definition.name)) visible.set(definition.name, definition);
      }
    }
    this.#visible.set(setup, visible);
    return visible;
  }

  /** A file and everything it requires, closest first. */
  #reachable(path: string): string[] {
    const found = [path];
    for (const file of found) { // which grows meanwhile
      for (const required of this.#sources.get(file)?.requires ?? []) {
        if (this.#sources.has(required) && !found.includes(required)) found.push(required);
      }
    }
    return found;
  }
}

function idOf(name: string, definition: Definition | null): string {
  return `${definition?.path ?? ''}#${name}`;
}

/** Functions of Pollen and Racket that look like tags are not worth a place in the list. */
function isElementName(name: string): boolean {
  return /^[a-z][a-z0-9]*(?:-[a-z0-9]+)*$/.test(name)
    && !/^(?:define|define-meta|require|provide|select|select-.*|when|when-.*|if|let|for|for-.*|hash-.*|string-.*|apply|root|include.*)$/.test(name);
}

function formsOf(uses: readonly Use[]): Form[] {
  const groups = new Map<string, Use[]>();
  for (const use of uses) {
    const keywords = use.args.flatMap(({ keyword }) => keyword ?? []).sort();
    const others = use.args.filter(({ keyword }) => keyword === null).map(({ kind }) => kind);
    const key = [...keywords, ...others].join(' ');
    const group = groups.get(key);
    if (group) group.push(use);
    else groups.set(key, [use]);
  }
  return [...groups]
    .flatMap(([key, group]) => {
      const byLength = [...group].sort((a, b) => a.source.length - b.source.length);
      const example = byLength[byLength.length >> 1];
      return example ? [{ key, uses: group, example }] : [];
    })
    .sort((a, b) => b.uses.length - a.uses.length);
}

export interface UsedValue {
  readonly source: string;
  readonly kind: Argument['kind'];
  readonly count: number;
  /** Whether it is used in the file at hand. */
  readonly here: boolean;
}

/** What an argument has been given, most relevant first: this file's values, then the most common. */
export function valuesOf(tag: Tag, argument: string, path: string | null = null): UsedValue[] {
  const values = new Map<string, UsedValue>();
  for (const use of tag.uses) {
    const names = namesOf(use.args, tag.definition?.params ?? []);
    for (const [i, { source, kind }] of use.args.entries()) {
      if (names[i] !== argument) continue;
      const known = values.get(source);
      values.set(source, {
        source, kind, count: (known?.count ?? 0) + 1, here: use.path === path || (known?.here ?? false),
      });
    }
  }
  return [...values.values()].sort((a, b) => Number(b.here) - Number(a.here) || b.count - a.count);
}

/** Every argument a tag can take or has taken. */
export function argumentNames(tag: Tag): { readonly name: string; readonly optional: boolean; readonly uses: number }[] {
  const params = tag.definition?.params ?? [];
  const uses = new Map(params.filter(({ kind }) => kind !== 'rest').map(({ name }) => [name, 0]));
  for (const use of tag.uses) {
    for (const name of new Set(namesOf(use.args, params))) uses.set(name, (uses.get(name) ?? 0) + 1);
  }
  return [...uses].map(([name, count]) => ({
    name,
    uses: count,
    optional: params.find((param) => param.name === name)?.optional ?? count < tag.uses.length,
  }));
}
