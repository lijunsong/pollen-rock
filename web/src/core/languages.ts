import type { Command, Node } from './parser';
import { isDefaultTemplate, isPage, nameOf, outputsOf } from './paths';
import { lineStart } from './positions';

/** What a file is written in: one of Pollen's dialects, the text of a template, Racket code, or null for anything else. */
export type Dialect = 'markup' | 'markdown' | 'preprocessor' | 'pagetree' | 'template' | 'racket' | null;

const BY_EXTENSION: ReadonlyMap<string, Dialect> = new Map([
  ['pm', 'markup'], ['pmd', 'markdown'], ['pp', 'preprocessor'], ['ptree', 'pagetree'], ['p', 'template'],
  ['rkt', 'racket'], ['scrbl', 'racket'],
]);

const BY_LANG: ReadonlyMap<string, Dialect> = new Map([
  ['pollen/markup', 'markup'], ['pollen/markdown', 'markdown'], ['pollen/pre', 'preprocessor'], ['pollen/ptree', 'pagetree'],
]);

/**
 * The first line of a source decides, as in Pollen: "feed.xml.pp" can be written in plain
 * Racket. Only "#lang pollen" leaves it to the extension.
 */
export function dialectOf(path: string, text: string): Dialect {
  const extension = path.slice(path.lastIndexOf('.') + 1);
  const usual = BY_EXTENSION.get(extension) ?? (isDefaultTemplate(path) ? 'template' : null);
  if (usual === null || usual === 'racket' || usual === 'template') return usual;
  const lang = /^\s*#lang\s+(\S+)/.exec(text)?.[1];
  if (lang === undefined || lang === 'pollen') return usual;
  return BY_LANG.get(lang) ?? 'racket';
}

/** Whether a source is text to write, and not code, whatever its name says. */
export function isProse(path: string, dialect: Dialect): boolean {
  return (isPage(path) || /\.(?:md|txt)$/.test(path)) && dialect !== 'racket';
}

/** Whether the command character starts a command in it. */
export function hasCommands(dialect: Dialect): boolean {
  return dialect !== null && dialect !== 'racket';
}

/**
 * Where Pollen makes one text of everything that commands give. Of Markdown it then
 * makes an X-expression, which is `doc` in the template; other files stay text. In
 * markup, an X-expression from a command goes into `doc` as it is.
 */
export type TextDialect = 'markdown' | 'preprocessor';

export function isTextDialect(dialect: Dialect): dialect is TextDialect {
  return dialect === 'markdown' || dialect === 'preprocessor';
}

/**
 * Tags can be written in any kind of file. This is the name of the file around
 * them, which tells its language: "a.py" for "a.py.pp". Null if that is Pollen.
 */
export function hostFile(path: string, dialect: Dialect): string | null {
  const name = nameOf(path);
  switch (dialect) {
    case 'markup':
    case 'pagetree':
      return null;
    case 'markdown':
      return name.replace(/\.pmd?$/, '.md');
    case 'racket':
      return name.endsWith('.scrbl') ? name : name.replace(/(?:\.rkt)?$/, '.rkt');
    case 'preprocessor':
    case 'template':
    case null:
      return nameOf(outputsOf(path, ['html'])[0] ?? path);
    default:
      return dialect satisfies never;
  }
}

/** Commands that leave nothing in the text. */
const SILENT = /^\(?(?:define|require|local-require|provide)(?![^\s()[\]{}-])/;

/**
 * The document as its own language should see it, with every character still at
 * the same place. No language knows ◊, so a command in the middle of one would be
 * a mistake there, and colour everything after it wrongly. Instead
 *
 * - a command without a body becomes a name of the same length, because names are
 *   allowed almost everywhere a value is: "color: ◊(f x);" is "color: xxxxxx;";
 * - of one with a body only the body is left, which is in the same language.
 */
export function hostText(text: string, nodes: readonly Node[], { isProse }: { isProse: boolean }): string {
  let result = '';
  let position = 0;
  /** Puts something else in place of the text up to `to`. Lines stay lines. */
  const replace = (to: number, name = 0) => {
    const [first = '', ...rest] = text.slice(position, to).split('\n');
    const start = 'x'.repeat(Math.min(name, first.length)).padEnd(first.length);
    result += [start, ...rest.map((line) => ' '.repeat(line.length))].join('\n');
    position = to;
  };
  const keep = (to: number) => {
    result += text.slice(position, to);
    position = to;
  };
  const visit = (node: Node, prefix = '') => {
    keep(node.from - prefix.length);
    if (node.kind === 'comment') replace(node.to);
    else if (node.kind === 'values') replace(node.to, Infinity);
    else if (!node.body) replace(node.to, isSilent(text, node) ? 0 : Infinity);
    else {
      const { content } = node.body;
      const inner = text.slice(node.body.from, content.from - 1); // "|" in "|{a |◊b{c}}|"
      // Four spaces at the start of a line would make it code in Markdown
      const isIndent = isProse && text.slice(lineStart(text, node.from), node.from).trim() === ''
        && /^[^\n]*\S/.test(text.slice(content.from, node.to));
      replace(content.from, isIndent ? content.from - node.from - 1 : 0);
      node.children.filter(({ from }) => from >= content.from).forEach((child) => { visit(child, inner); });
      keep(content.to);
      replace(node.to);
    }
  };
  replace(/^\s*#lang[^\n]*/.exec(text)?.[0].length ?? 0);
  nodes.forEach((node) => { visit(node); });
  keep(text.length);
  return result;
}

function isSilent(text: string, { head }: Command): boolean {
  return head !== null && SILENT.test(text.slice(head.from, head.to));
}

/** Where to start writing. Typing before the #lang line would break the document. */
export function startOf(text: string): number {
  return /^#lang .*\n+/.exec(text)?.[0].length ?? 0;
}
