import type { Span } from './positions';

// Paths are relative to the project and separated by "/"; "" is the project itself.

export function joinPath(directory: string, name: string): string {
  return directory === '' ? name : `${directory}/${name}`;
}

/** The directories a path is in, outermost first, without the project itself. */
export function ancestors(path: string): string[] {
  const names = path.split('/').slice(0, -1);
  return names.map((_, i) => names.slice(0, i + 1).join('/'));
}

/** The directory a path is directly in; "" is the project itself. */
export function parentOf(path: string): string {
  return ancestors(path).at(-1) ?? '';
}

export function nameOf(path: string): string {
  return path.slice(path.lastIndexOf('/') + 1);
}

/** Where `path` is after `from`, which may be a directory it is in, was moved to `to`. */
export function movedPath(path: string, from: string, to: string): string {
  return isWithin(path, from) ? to + path.slice(from.length) : path;
}

export function isWithin(path: string, ancestor: string): boolean {
  return path === ancestor || path.startsWith(`${ancestor}/`);
}

/** Whether a file is one of Pollen's source files, which it makes others from. */
export function isSource(path: string): boolean {
  return /[^/]\.(?:pmd?|pp|p|ptree|scrbl)$/.test(path);
}

/** Whether a file is written in Pollen or Racket, and so can use or define tags. The server sends these. */
export function mayHaveTags(path: string): boolean {
  return /\.(?:rkt|pmd?|pp|p)$/.test(path);
}

/** Whether a file is markup or Markdown, which Pollen puts in a template. */
export function isPage(path: string): boolean {
  return /\.pmd?$/.test(path);
}

/** Whether a file is mostly text to read, and not code. */
export function isProse(path: string): boolean {
  return isPage(path) || /\.(?:md|txt)$/.test(path);
}

/** Whether Pollen finds this template without being told its name. */
export function isDefaultTemplate(path: string): boolean {
  return nameOf(path).startsWith('template.');
}

/** Whether Pollen could use `path`, a template with the usual name, for `document`. */
export function isTemplateFor(path: string, document: string): boolean {
  const directory = parentOf(path);
  return isPage(document) && isDefaultTemplate(path) && (directory === '' || isWithin(document, directory));
}

/**
 * The output files of a source, by the rules of Pollen: "a.html" for "a.html.pm" and
 * "a_html.pm", and one for each target for "a.poly.pm". None for other files.
 */
export function outputsOf(path: string, polyTargets: readonly string[]): string[] {
  const scribble = /^(.*[^/])\.scrbl$/.exec(path)?.[1];
  if (scribble !== undefined) return [`${scribble}.html`];
  const name = /^(.*[^/])\.(?:pmd?|pp|p)$/.exec(path)?.[1];
  if (name === undefined) return [];
  const output = nameOf(name).includes('.') ? name : name.replace(/_([^_/]+)$/, '.$1');
  if (!output.endsWith('.poly')) return [output];
  return polyTargets.map((target) => output.replace(/poly$/, target));
}

/** The one output file of a source. Null if it has none or, as a poly source, may have several. */
export function outputOf(path: string): string | null {
  return outputsOf(path, [])[0] ?? null;
}

/** Entries without those that Pollen makes from others: they are edited through their source. */
export function withoutOutputs<E extends { readonly name: string }>(entries: readonly E[], polyTargets: readonly string[]): E[] {
  const outputs = new Set(entries.flatMap(({ name }) => outputsOf(name, polyTargets)));
  return entries.filter(({ name }) => !outputs.has(name));
}

/** How the editor can show an output file: as a page it can look into, as the browser does, or as text. */
export type OutputKind = 'page' | 'browser' | 'text';

export function outputKind(output: string): OutputKind {
  if (/\.x?html?$/i.test(output)) return 'page';
  return /\.(?:pdf|svg|png|jpe?g|gif|webp|avif)$/i.test(output) ? 'browser' : 'text';
}

/** A file's name in two parts: that of its output, as in Pollen's dashboard, and the source extension. */
export function nameParts(name: string): readonly [string, string] {
  const extension = /[^/](\.(?:pmd?|pp|p))$/.exec(name)?.[1] ?? '';
  return [name.slice(0, name.length - extension.length), extension];
}

/** The names of files that are shown together. Those with the same name also say where they are. */
export function distinctNames(paths: readonly string[]): string[] {
  const names = paths.map(nameOf);
  return names.map((name, i) =>
    names.indexOf(name) === names.lastIndexOf(name) ? name : `${name} (${parentOf(paths[i] ?? '') || 'project root'})`);
}

/** The part of a path that people usually want to change: "a" in "dir/a.html.pm". */
export function stem(path: string): Span {
  const from = path.lastIndexOf('/') + 1;
  const dot = path.indexOf('.', from + 1);
  return { from, to: dot < 0 ? path.length : dot };
}
