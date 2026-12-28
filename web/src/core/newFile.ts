import type { DirectoryBeginningsResult } from '../protocol/messages';
import { startOf } from './languages';
import { beginningWith, commonest, nameFrom, openingOf, type Start } from './opening';
import { isPage, isSource, joinPath, pageParts } from './paths';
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

const MARKUP: NewKind = { id: 'markup', title: 'Markup', description: 'Writing with tags', extension: '.pm', output: '.html' };

export const NEW_KINDS: readonly NewKind[] = [
  MARKUP,
  { id: 'markdown', title: 'Markdown', description: 'Markdown with tags in it', extension: '.pmd', output: '.html' },
  { id: 'preprocessor', title: 'Preprocessor', description: 'Commands in CSS or other text', extension: '.pp', output: '' },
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
  /** Null until someone chooses. Until then it is what the others in the directory are. */
  readonly kind: NewKind | null;
  readonly directory: string;
  /** A name, or words to make one from. Null until someone types. */
  readonly typed: string | null;
  /** Whether to begin like the others. */
  readonly isSuggested: boolean;
}

export interface NewFileForm {
  readonly kind: NewKind;
  readonly typed: string;
  /** What it starts with is a whole name, to be replaced or taken as it is. */
  readonly isWhole: boolean;
  /** The tag that gets the words one types. Null if none does. */
  readonly namedAfter: string | null;
  /** What it could begin with. */
  readonly beginning: string;
  /** What it makes. Without a name, as if it were called "name". */
  readonly entry: NewEntry;
}

export function newFileForm(
  { kind: chosen, directory, typed, isSuggested }: NewFileInput, beginnings: DirectoryBeginningsResult, index: TagIndex, today: string,
): NewFileForm {
  const kind = chosen ?? kindOf(beginnings);
  const written = (typed ?? '').trim();
  const plain = newEntry(kind, directory, written || 'name', index);
  if (kind.id === 'folder' || !isPage(plain.path)) {
    return { kind, typed: typed ?? '', isWhole: false, namedAfter: null, beginning: '', entry: plain };
  }
  const opening = openingOf(beginnings, index.setupFor(plain.path).commandChar, today);
  const { lead, after } = opening.naming;
  const { stem, words } = nameFrom(opening.naming, typed ?? lead.start);
  const begun = beginningWith(opening, words);
  const hasOutput = words === '' && stem.replace(lead.pattern, '').includes('.');
  return {
    kind,
    typed: typed ?? lead.start,
    isWhole: lead.isWhole,
    namedAfter: isSuggested && after ? after.label : null,
    beginning: begun.text,
    entry: newEntry(kind, directory, hasOutput ? stem : (stem || 'name') + outputLike(beginnings, kind), index, isSuggested ? begun : NOTHING),
  };
}

/** What most of the pages are. */
function kindOf({ files }: DirectoryBeginningsResult): NewKind {
  const [extension] = commonest(files.map(({ name }) => pageParts(name)[2]), (one) => one);
  return NEW_KINDS.find((kind) => kind.extension === extension) ?? MARKUP;
}

/** What the names of most pages have before the source extension, such as ".poly", which not everyone uses for web pages. */
function outputLike({ files }: DirectoryBeginningsResult, { output }: NewKind): string {
  return commonest(files.flatMap(({ name }) => pageParts(name)[1] || []), (one) => one)[0] ?? output;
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
