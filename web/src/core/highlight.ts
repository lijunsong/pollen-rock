import type { Node } from './parser';
import type { Span } from './positions';

/** A piece of source to colour. */
export interface Token extends Span {
  readonly kind: 'name' | 'keyword' | 'string' | 'comment';
}

/** What to colour in Pollen markup. Text stays as it is. */
export function tokensOf(text: string, nodes: readonly Node[]): Token[] {
  const lang = /^\s*#lang[^\n]*/.exec(text)?.[0].length;
  const tokens: Token[] = lang === undefined ? [] : [{ from: 0, to: lang, kind: 'keyword' }];
  const visit = (node: Node) => {
    if (node.kind === 'comment') {
      tokens.push({ from: node.from, to: node.to, kind: 'comment' });
      return;
    }
    const { datums } = node;
    const head = node.kind === 'command' ? node.head : null;
    const isName = head ? text[head.from] !== '(' : /^.\|[^\s()[\]{}"]+\|$/u.test(text.slice(node.from, node.to));
    tokens.push({ from: node.from, to: isName ? (head ?? node).to : node.from + 1, kind: 'name' });
    if (isName && !head) return;
    const code = [...(head && !isName ? [head] : []), ...(datums ?? [])];
    for (const span of code) {
      const own = node.children.filter((child) => span.from <= child.from && child.to <= span.to);
      tokens.push(...racketTokens(text, span).filter((token) =>
        !own.some((child) => child.from < token.to && token.from < child.to)));
    }
    node.children.forEach(visit);
  };
  nodes.forEach(visit);
  return tokens;
}

/** All of the source that belongs to commands, and not to the text they are in or around. */
export function syntaxOf(nodes: readonly Node[]): Span[] {
  return nodes.flatMap((node): Span[] => {
    if (node.kind !== 'command' || !node.body) return [node];
    const { content } = node.body;
    const inside = node.children.filter(({ from }) => from >= content.from);
    return [{ from: node.from, to: content.from }, ...syntaxOf(inside), { from: content.to, to: node.to }];
  });
}

const RACKET = /("(?:\\[^]|[^"\\])*"?)|(;[^\n]*|#\|[^]*?(?:\|#|$))|(#:[^\s()[\]{}"]+|(?<=\()(?:define[^\s()[\]{}"]*|let\*?|lambda|λ|if|cond|when|unless|for[^\s()[\]{}"]*|require|provide|module\+?)(?=[\s)]))/g;

/** What to colour in Racket code. */
export function racketTokens(text: string, { from, to }: Span = { from: 0, to: text.length }): Token[] {
  return [...text.slice(from, to).matchAll(RACKET)].map((match): Token => ({
    from: from + match.index,
    to: from + match.index + match[0].length,
    kind: match[1] !== undefined ? 'string' : match[2] !== undefined ? 'comment' : 'keyword',
  }));
}
