import { racketTokens, tokensOf, type Token } from '../core/highlight';
import { parse } from '../core/parser';

export interface Piece {
  readonly text: string;
  readonly className: string | undefined;
}

/** Source cut into pieces of one colour. */
export function piecesOf(source: string, commandChar: string | null): Piece[] {
  const tokens = commandChar === null ? racketTokens(source) : tokensOf(source, parse(source, commandChar).nodes);
  const pieces: Piece[] = [];
  let position = 0;
  const add = (to: number, kind?: Token['kind']) => {
    if (to > position) pieces.push({ text: source.slice(position, to), className: kind && `pr-${kind}` });
    position = Math.max(position, to);
  };
  for (const { from, to, kind } of tokens.sort((a, b) => a.from - b.from)) {
    add(from);
    add(to, kind);
  }
  add(source.length);
  return pieces;
}

export function drawSource(parent: HTMLElement, source: string, commandChar: string): void {
  for (const { text, className } of piecesOf(source, commandChar)) {
    const span = document.createElement('span');
    span.textContent = text;
    if (className !== undefined) span.className = className;
    parent.append(span);
  }
}
