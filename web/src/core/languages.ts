import { nameOf, outputOf } from './paths';

export type Language = 'pollen' | 'racket' | 'css' | 'javascript' | 'html' | 'markdown' | 'text';

const BY_EXTENSION: Readonly<Record<string, Language>> = {
  rkt: 'racket', scrbl: 'racket', scm: 'racket', ss: 'racket',
  css: 'css', js: 'javascript', mjs: 'javascript', ts: 'javascript', json: 'javascript',
  html: 'html', htm: 'html', svg: 'html', xml: 'html', md: 'markdown', pmd: 'markdown',
};

/** The language around the commands: "a.css.pp" is CSS, and a page is Pollen itself. */
export function languageOf(path: string): Language {
  if (/\.(?:pm|ptree)$/.test(path)) return 'pollen';
  const inner = /\.p$/.test(path) ? path.replace(/\.p$/, '') : path.endsWith('.pp') ? (outputOf(path) ?? path) : path;
  const extension = /\.([^.]+)$/.exec(nameOf(inner))?.[1]?.toLowerCase() ?? '';
  return BY_EXTENSION[extension] ?? 'text';
}

/** Whether ◊ starts a command in this file. */
export function hasCommands(path: string): boolean {
  return /\.(?:pmd?|pp|p|ptree)$/.test(path);
}

const NAMES: Record<Language, string> = {
  pollen: 'Pollen', racket: 'Racket', css: 'CSS', javascript: 'JavaScript', html: 'HTML', markdown: 'Markdown', text: 'Text',
};

export function describeLanguage(path: string): string {
  const name = NAMES[languageOf(path)];
  return hasCommands(path) && name !== 'Pollen' ? `${name} with Pollen` : name;
}
