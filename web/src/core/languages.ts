import type { Command, Node } from './parser';
import { nameOf, outputOf } from './paths';

/** Whether ◊ starts a command in this file. */
export function hasCommands(path: string): boolean {
  return /\.(?:pmd?|pp|p|ptree)$/.test(path);
}

/**
 * Tags can be written in any kind of file. This is the name of the file around
 * them, which tells its language: "a.py" for "a.py.pp". Null if that is Pollen.
 */
export function hostFile(path: string): string | null {
  if (/\.(?:pm|ptree)$/.test(path)) return null;
  if (path.endsWith('.pmd')) return nameOf(path).replace(/pmd$/, 'md');
  return nameOf(outputOf(path) ?? path.replace(/\.p$/, ''));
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
      const isIndent = isProse && text.slice(text.lastIndexOf('\n', node.from - 1) + 1, node.from).trim() === ''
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
