import { isSource, joinPath } from './paths';
import type { TagIndex } from './tags';

/** What the user can make. Those of Pollen have the names that its documentation uses. */
export interface NewKind {
  readonly id: 'markup' | 'markdown' | 'preprocessor' | 'pagetree' | 'template' | 'racket' | 'static' | 'folder';
  readonly title: string;
  readonly description: string;
  /** What the name of such a file ends with. */
  readonly extension: string;
  /** Of its output file, for a name that does not say. */
  readonly output: string;
}

export const NEW_KINDS: readonly NewKind[] = [
  { id: 'markup', title: 'Markup', description: 'Writing with tags', extension: '.pm', output: '.html' },
  { id: 'markdown', title: 'Markdown', description: 'Markdown with tags in it', extension: '.pmd', output: '.html' },
  { id: 'preprocessor', title: 'Preprocessor', description: 'Any text, such as styles.css, with commands in it', extension: '.pp', output: '' },
  { id: 'pagetree', title: 'Pagetree', description: 'The order of pages', extension: '.ptree', output: '' },
  { id: 'template', title: 'Template', description: 'What goes around your pages', extension: '.p', output: '.html' },
  { id: 'racket', title: 'Racket', description: 'Tag functions and settings', extension: '.rkt', output: '' },
  { id: 'static', title: 'Static file', description: 'Any other file, used as it is', extension: '', output: '' },
  { id: 'folder', title: 'Folder', description: 'A place for more files', extension: '', output: '' },
];

export interface NewEntry {
  readonly path: string;
  /** Null for a folder. */
  readonly text: string | null;
  /** What it will be rendered to, if anything. */
  readonly outputs: readonly string[];
}

/** `name` is that of the output, such as "index.html" or just "index", or of the whole file. */
export function newEntry(kind: NewKind, directory: string, name: string, index: TagIndex): NewEntry {
  const path = joinPath(directory, isComplete(kind, name) ? name : name + (name.includes('.') ? '' : kind.output) + kind.extension);
  const { commandChar } = index.setupFor(path);
  return { path, text: kind.id === 'folder' ? null : textFor(kind, path, commandChar), outputs: index.outputsOf(path) };
}

/** Whoever types a source extension knows what they want. */
function isComplete({ extension }: NewKind, name: string): boolean {
  return extension === '' || name.endsWith(extension) || isSource(name);
}

function textFor({ id }: NewKind, path: string, commandChar: string): string {
  if (path.endsWith('.rkt')) return '#lang racket/base\n\n';
  if (id === 'template') return /\.html(?:\.p)?$/.test(path) ? htmlTemplate(commandChar) : '';
  return /\.(?:pmd?|pp|ptree)$/.test(path) ? '#lang pollen\n\n' : '';
}

function htmlTemplate(commandChar: string): string {
  return `<!DOCTYPE html>
<html lang="en">
  <head>
    <meta charset="utf-8">
    <title>${commandChar}(or (select-from-metas 'title metas) here)</title>
  </head>
  <body>
    ${commandChar}(->html doc #:splice? #t)
  </body>
</html>
`;
}
