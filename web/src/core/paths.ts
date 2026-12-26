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

/** Where `path` is after `from`, which may be a directory it is in, was moved to `to`. */
export function movedPath(path: string, from: string, to: string): string {
  return isWithin(path, from) ? to + path.slice(from.length) : path;
}

export function isWithin(path: string, ancestor: string): boolean {
  return path === ancestor || path.startsWith(`${ancestor}/`);
}

/** What Pollen renders a source to: "a.html" for "a.html.pm" and "a_html.pm". Null for other files. */
export function outputOf(path: string): string | null {
  const output = /^(.*[^/])\.(?:pm|pmd|pp)$/.exec(path)?.[1];
  if (output === undefined) return null;
  const name = output.slice(output.lastIndexOf('/') + 1);
  return name.includes('.') ? output : output.replace(/_([^_/]+)$/, '.$1');
}

/** The part of a path that people usually want to change: "a" in "dir/a.html.pm". */
export function stem(path: string): Span {
  const from = path.lastIndexOf('/') + 1;
  const dot = path.indexOf('.', from + 1);
  return { from, to: dot < 0 ? path.length : dot };
}
