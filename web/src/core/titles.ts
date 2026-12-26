import { unescape } from './args';
import { expressions, type Command, type ParseResult } from './parser';
import { isPage, nameOf, outputOf, parentOf } from './paths';
import { read, type Span } from './positions';

/**
 * What a page calls itself, as far as its source tells without running it:
 * ◊title{…}, ◊(define-meta title "…"), or the first heading of Markdown.
 */
export function titleIn(path: string, text: string, { nodes }: ParseResult): string | null {
  for (const node of nodes) {
    if (node.kind !== 'command' || !node.head) continue;
    const title = titleGivenBy(text, node, node.head)?.replace(/\s+/g, ' ').trim();
    if (title) return title;
  }
  const heading = path.endsWith('.pmd') ? /^#{1,6}[ \t]+(.+?)[ \t]*#*$/m.exec(text) : null;
  if (heading?.[1] === undefined) return null;
  const end = heading.index + heading[0].length;
  return nodes.some(({ from, to }) => from < end && to > heading.index) ? null : heading[1];
}

function titleGivenBy(text: string, { datums, body, children }: Command, head: Span): string | null {
  const name = read(text, head);
  if (name.startsWith('(')) {
    const [form, key, value, ...rest] = expressions(text, head).map((datum) => read(text, datum));
    const isTitle = form === 'define-meta' && key === 'title' && rest.length === 0;
    return isTitle && value?.startsWith('"') ? unescape(value.slice(1, -1)) : null;
  }
  const isTitle = /^title$/i.test(name) || (name === 'define-meta' && datums?.map((datum) => read(text, datum)).join(' ') === 'title');
  return isTitle && body && children.length === 0 ? read(text, body.content) : null;
}

/** Whether a file is something to read, such as a web page or a PDF, rather than what that is made with. */
export function isForReaders(path: string): boolean {
  return isPage(path) || /\.html?$/.test(outputOf(path) ?? path);
}

/** What to call a file: the title of a page, or its name if it has none. */
export function labelOf(path: string, title: string | null): string {
  if (!isForReaders(path)) return nameOf(path);
  return title ?? nameOf(outputOf(path) ?? path).replace(/\.html?$/, '');
}

/** What to call files that are listed together. Those with the same title also say where they are. */
export function labelsOf(paths: readonly string[], titleOf: (path: string) => string | null): string[] {
  const labels = paths.map((path) => labelOf(path, titleOf(path)));
  return labels.map((label, i) => {
    const path = paths[i] ?? '';
    const same = paths.filter((_, j) => labels[j] === label);
    if (same.length === 1) return label;
    const isElsewhere = same.filter((other) => parentOf(other) === parentOf(path)).length === 1;
    return `${label} (${isElsewhere ? parentOf(path) || 'top folder' : nameOf(path)})`;
  });
}
