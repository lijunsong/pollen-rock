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

/** Whether `path` is a template that Pollen could use for `document`. */
export function isTemplateFor(path: string, document: string): boolean {
  const directory = parentOf(path);
  return isPage(document) && nameOf(path).startsWith('template.') && (directory === '' || isWithin(document, directory));
}

/** Whether a file is written in Pollen or Racket, and so can use or define tags. */
export function isSource(path: string): boolean {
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

export type TextKind = 'markdown' | 'preprocessor';

/**
 * Where Pollen makes one text of everything that commands give. Of Markdown it then
 * makes an X-expression, which is `doc` in the template; other files stay text. Null
 * for markup, where an X-expression from a command goes into `doc` as it is.
 */
export function textKind(path: string): TextKind | null {
  return path.endsWith('.pmd') ? 'markdown' : path.endsWith('.pp') ? 'preprocessor' : null;
}

/** What Pollen renders a source to: "a.html" for "a.html.pm" and "a_html.pm". Null for other files. */
export function outputOf(path: string): string | null {
  const output = /^(.*[^/])\.(?:pm|pmd|pp)$/.exec(path)?.[1];
  if (output === undefined) return null;
  return nameOf(output).includes('.') ? output : output.replace(/_([^_/]+)$/, '.$1');
}

/** Entries without those that Pollen makes from others: they are edited through their source. */
export function withoutOutputs<E extends { readonly name: string }>(entries: readonly E[]): E[] {
  const outputs = new Set(entries.map(({ name }) => outputOf(name)));
  return entries.filter(({ name }) => !outputs.has(name));
}

/** The part of a path that people usually want to change: "a" in "dir/a.html.pm". */
export function stem(path: string): Span {
  const from = path.lastIndexOf('/') + 1;
  const dot = path.indexOf('.', from + 1);
  return { from, to: dot < 0 ? path.length : dot };
}
