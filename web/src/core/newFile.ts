import { joinPath, outputOf } from './paths';

/** What the user can make, in words that say what it is for. */
export interface NewKind {
  readonly id: 'page' | 'markdown' | 'stylesheet' | 'script' | 'racket' | 'template' | 'folder';
  readonly title: string;
  readonly description: string;
  /** Added to a name without an extension. */
  readonly extension: string;
  readonly text: string;
}

const LANG = '#lang pollen\n\n';

export const NEW_KINDS: readonly NewKind[] = [
  { id: 'page', title: 'Page', description: 'Writing with tags', extension: '.html.pm', text: LANG },
  { id: 'markdown', title: 'Markdown page', description: 'Markdown with tags in it', extension: '.html.pmd', text: LANG },
  { id: 'stylesheet', title: 'Stylesheet', description: 'CSS with Pollen in it', extension: '.css.pp', text: LANG },
  { id: 'script', title: 'Script', description: 'JavaScript with Pollen in it', extension: '.js.pp', text: LANG },
  { id: 'racket', title: 'Racket code', description: 'Tag functions and helpers', extension: '.rkt', text: '#lang racket/base\n\n' },
  {
    id: 'template',
    title: 'Template',
    description: 'The HTML around your pages',
    extension: '.html.p',
    text: `<!DOCTYPE html>
<html lang="en">
  <head>
    <meta charset="utf-8">
    <title>◊(or (select-from-metas 'title metas) here)</title>
  </head>
  <body>
    ◊(->html doc #:splice? #t)
  </body>
</html>
`,
  },
  { id: 'folder', title: 'Folder', description: 'A place for more files', extension: '', text: '' },
];

export interface NewEntry {
  readonly path: string;
  /** Null for a folder. */
  readonly text: string | null;
  /** What it will be rendered to, if anything. */
  readonly output: string | null;
}

export function newEntry(kind: NewKind, directory: string, name: string): NewEntry {
  if (kind.id === 'folder') return { path: joinPath(directory, name), text: null, output: null };
  // Whoever types an extension knows what they want
  const path = joinPath(directory, name.includes('.') ? name : name + kind.extension);
  const text = path.endsWith(kind.extension) ? kind.text : /\.(?:pmd?|pp|ptree)$/.test(path) ? LANG : '';
  return { path, text, output: outputOf(path) };
}
