import type { Beginning } from '../protocol/messages';
import { startOf } from './languages';
import { beginningWith, openingOf, slug, type Naming, type OpeningTag, type Start } from './opening';
import { isPage, isSource, joinPath } from './paths';
import type { Span } from './positions';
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
  /** Where one goes with Tab in it. The last is where the text goes. */
  readonly stops: readonly Span[];
  /** What it will be rendered to, if anything. */
  readonly outputs: readonly string[];
}

/** What someone chose and typed. */
export interface NewFileInput {
  readonly kind: NewKind;
  readonly directory: string;
  /** Null until someone types it. Until then it follows what files there are named after. */
  readonly name: string | null;
  /** What is written in the blank that files are named after. */
  readonly named: string;
  /** Whether to begin with a tag, by its key, where someone chose that. */
  readonly choices: ReadonlyMap<string, boolean>;
}

export interface NewFileForm {
  readonly name: string;
  /** What files in the directory are named after. Null if that is nothing in them. */
  readonly naming: Naming;
  /** Tags to begin with, or not. */
  readonly offered: readonly { readonly tag: OpeningTag; readonly isChosen: boolean }[];
  /** What it makes. Without a name, as if it had one. */
  readonly entry: NewEntry;
}

/** `beginnings`: of the files in the directory, the newest first. */
export function newFileForm(
  { kind, directory, name, named, choices }: NewFileInput, beginnings: readonly Beginning[], index: TagIndex, today: string,
): NewFileForm {
  const entry = (written: string, start?: Start) => newEntry(kind, directory, written.trim() || 'name', index, start);
  const { path } = entry(name ?? '');
  if (kind.id === 'folder' || !isPage(path)) return { name: name ?? '', naming: null, offered: [], entry: entry(name ?? '') };
  const { tags, naming } = openingOf(beginnings, index.setupFor(path).commandChar, today);
  const isChosen = ({ key, isUsual }: OpeningTag) => choices.get(key) ?? isUsual;
  const asked = naming?.kind === 'blank' ? naming.tag : null;
  const shown = name ?? nameFrom(naming, named);
  return {
    name: shown,
    naming,
    offered: tags.filter((tag) => tag !== asked).map((tag) => ({ tag, isChosen: isChosen(tag) })),
    entry: entry(shown, beginningWith(tags.filter((tag) => tag === asked || isChosen(tag)), naming, named.trim())),
  };
}

function nameFrom(naming: Naming, named: string): string {
  switch (naming?.kind) {
    case undefined:
      return '';
    case 'today':
      return naming.name;
    case 'blank':
      return slug(named, naming.separator);
    default:
      return naming satisfies never;
  }
}

const NOTHING: Start = { text: '', stops: [{ from: 0, to: 0 }] };

/** `name` is that of the output, such as "index.html" or just "index", or of the whole file. `start`: what a page begins with. */
export function newEntry(kind: NewKind, directory: string, name: string, index: TagIndex, start = NOTHING): NewEntry {
  const path = joinPath(directory, isComplete(kind, name) ? name : name + (name.includes('.') ? '' : kind.output) + kind.extension);
  const outputs = index.outputsOf(path);
  if (kind.id === 'folder') return { path, text: null, stops: [], outputs };
  const text = textFor(kind, path, index.setupFor(path).commandChar);
  const at = startOf(text);
  return { path, text: text + start.text, stops: start.stops.map(({ from, to }) => ({ from: at + from, to: at + to })), outputs };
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
