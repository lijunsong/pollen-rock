import type { Span } from './positions';

/**
 * Parses Pollen's command syntax: where commands are and what they were given.
 *
 * It follows scribble/reader, which Pollen uses; tests/integration/parser.test.ts
 * compares the two. Unlike that reader it does not stop at the first mistake, so
 * the editor keeps working while someone is typing.
 *
 * Racket code inside [...] and (...) is only split into expressions. What it
 * means depends on the program, which is what document.build is for.
 */
export interface ParseResult {
  /** What is outside of any other command, in order. */
  readonly nodes: readonly Node[];
  /** In source order, including nested commands. */
  readonly commands: readonly Command[];
  readonly errors: readonly ParseError[];
}

export type Node = Command | Comment | Values;

export interface Command extends Span {
  readonly kind: 'command';
  /** The part right after the command character: em in ◊em{hi}, (f x) in ◊(f x). */
  readonly head: Span | null;
  /** The expressions in [...], or null without brackets. */
  readonly datums: readonly Datum[] | null;
  /** The text in {...}, or null without braces. */
  readonly body: Body | null;
  /** Commands anywhere inside this one, not counting commands inside those. */
  readonly children: readonly Node[];
}

export interface Comment extends Span {
  readonly kind: 'comment';
}

/** ◊|x|: what these expressions give, set apart from the text around it. */
export interface Values extends Span {
  readonly kind: 'values';
  readonly datums: readonly Datum[];
  readonly children: readonly Node[];
}

/** One Racket expression. */
export type Datum = Span;

export interface Body extends Span {
  /** Without the delimiters, which can be {} or forms like |{}|. */
  readonly content: Span;
}

export interface ParseError extends Span {
  readonly message: string;
}

export const DEFAULT_COMMAND_CHAR = '◊';

// Highlighting, completion and the command card often ask for the same revision.
let last: { text: string; commandChar: string; result: ParseResult } | undefined;

export function parse(text: string, commandChar = DEFAULT_COMMAND_CHAR): ParseResult {
  if (last?.text !== text || last.commandChar !== commandChar) {
    last = { text, commandChar, result: new Parser(text, commandChar).document() };
  }
  return last.result;
}

/** The expressions of a Racket file, or those inside a list or vector in it. */
export function expressions(text: string, list?: Span): Datum[] {
  return new Parser(text, DEFAULT_COMMAND_CHAR).expressions(list);
}

/** Whether a position is in the part of a command that is Racket code: after its start and before its text. */
export function isInCode(result: ParseResult, position: number): boolean {
  const command = commandsAt(result, position).at(-1);
  return command !== undefined && command.from < position && position < (command.body?.content.from ?? Infinity);
}

/** The commands around a position, outermost first. */
export function commandsAt(result: ParseResult, position: number): Command[] {
  const path: Command[] = [];
  let nodes: readonly Node[] = result.nodes;
  for (;;) {
    // Between two adjacent commands, prefer the one that starts here.
    const node = nodes.findLast(({ from, to }) => from <= position && position <= to);
    if (!node || node.kind === 'comment') return path;
    if (node.kind === 'command') path.push(node);
    nodes = node.children;
  }
}

/** The command that starts at a position. */
export function commandFrom(result: ParseResult, position: number): Command | undefined {
  return commandsAt(result, position).find(({ from }) => from === position);
}

/** The source of a command without its text: both ends of it, or all if it has no body. */
export function markupOf({ from, to, body }: Command): Span[] {
  return body ? [{ from, to: body.content.from }, { from: body.content.to, to }] : [{ from, to }];
}

const CLOSERS: Record<string, string> = { '(': ')', '[': ']', '{': '}' };
const MIRROR: Record<string, string> = {
  '(': ')', ')': '(', '[': ']', ']': '[', '{': '}', '}': '{', '<': '>', '>': '<',
};
// "|", any punctuation, "{"
const SPECIAL_BRACE = /\|[!-/:-?[\]^_`|}~]*\{/y;
const LANG_LINE = /^\s*#lang[ ]\S+/;
const QUOTE_PREFIX = /#?(?:'|`|,@?)/y;
const LINE_COMMENT = /[^\n]*(?:\n|$)[ \t]*/y;
const STRING_START = /(?:#(?:rx|px)?#?)?"/y;
const HERE_STRING = /#<<([^\n]*)\n/y;
const CHARACTER = /#\\(?:[0-7]{3}|u\{?[0-9a-fA-F]+\}?|U[0-9a-fA-F]+|\p{L}+|[^])/uy;
const COMPOUND_PREFIX = /#(?:hash(?:eqv|eq|alw)?|s|&|fl|fx|\d+)?(?=[([{])|#&/y;
const ATOM_END = /[\s()[\]{}",'`;]/;

class Parser {
  readonly errors: ParseError[] = [];
  position = 0;

  constructor(
    readonly text: string,
    readonly commandChar: string,
  ) {}

  document(): ParseResult {
    this.position = LANG_LINE.exec(this.text)?.[0].length ?? 0;
    const nodes: Node[] = [];
    while (this.commandChar && (this.position = this.text.indexOf(this.commandChar, this.position)) >= 0) {
      this.commandInText(nodes);
    }
    const commands: Command[] = [];
    function visit(node: Node): void {
      if (node.kind === 'command') commands.push(node);
      if (node.kind !== 'comment') node.children.forEach(visit);
    }
    nodes.forEach(visit);
    return { nodes, commands, errors: this.errors };
  }

  expressions(list?: Span): Datum[] {
    const start = list ? this.text.slice(list.from, list.to).search(/[([{]/) : -1;
    if (list && start < 0) return [];
    this.position = list ? list.from + start + 1 : (LANG_LINE.exec(this.text)?.[0].length ?? 0);
    const end = list ? list.to - 1 : this.text.length;
    const found: Datum[] = [];
    for (;;) {
      this.whitespaceAndComments([], false);
      if (this.position >= end) return found;
      const from = this.position;
      if (this.datum([], false)) found.push({ from, to: this.position });
      else this.position++; // a stray ")"
    }
  }

  // ------------------------------------------------------------ helpers

  at(expected: string): boolean {
    return this.text.startsWith(expected, this.position);
  }

  /** Moves past a sticky pattern if it matches here. */
  skip(pattern: RegExp): RegExpExecArray | null {
    pattern.lastIndex = this.position;
    const match = pattern.exec(this.text);
    if (match) this.position += match[0].length;
    return match;
  }

  error(from: number, message: string): void {
    this.errors.push({ from, to: Math.max(from + 1, Math.min(this.position, this.text.length)), message });
  }

  // ------------------------------------------------------------ commands

  /** Text has one form that Racket code does not: ◊|expression ...|, any number of them. */
  commandInText(nodes: Node[]): void {
    const start = this.position;
    if (this.at(`${this.commandChar}|`)) {
      this.position += this.commandChar.length + 1;
      const children: Node[] = [];
      const datums = this.datumsUntil('|', start, children);
      nodes.push({ kind: 'values', from: start, to: this.position, datums, children });
    } else {
      this.command(nodes);
    }
  }

  command(nodes: Node[]): void {
    const from = this.position;
    this.position += this.commandChar.length;

    if (this.position >= this.text.length || /\s/.test(this.text[this.position] ?? '')) {
      this.error(from, `Expected a command after ${this.commandChar}`);
      return;
    }
    if (this.at(';')) {
      this.position++;
      if (!this.body([])) this.skip(LINE_COMMENT);
      nodes.push({ kind: 'comment', from, to: this.position });
      return;
    }

    while (this.skip(QUOTE_PREFIX));
    const children: Node[] = [];
    let head: Span | null = null;
    let datums: Datum[] | null = null;
    let body = this.body(children);
    if (!body) {
      datums = this.brackets(children);
      if (!datums && this.at('|')) {
        // ◊'|x|: exactly one expression, and nothing may follow it
        const start = this.position++;
        const [only, ...more] = this.datumsUntil('|', start, children);
        if (!only || more.length > 0) this.error(start, 'Expected one expression between the bars');
        nodes.push({ kind: 'command', from, to: this.position, head: only ?? null, datums, body, children });
        return;
      }
      if (!datums) {
        const start = this.position;
        if (!this.datum(children, true)) {
          this.error(from, `Expected a command after ${this.commandChar}`);
          return;
        }
        head = { from: start, to: this.position };
        datums = this.brackets(children);
      }
      body = this.body(children);
      // ◊"text" alone is a way to quote text, not a command
      if (head && !datums && !body && this.text[head.from] === '"') return;
    }
    nodes.push({ kind: 'command', from, to: this.position, head, datums, body, children });
  }

  brackets(children: Node[]): Datum[] | null {
    if (!this.at('[')) return null;
    const from = this.position++;
    return this.datumsUntil(']', from, children);
  }

  /** {text} or |{text}|, with any punctuation between the bar and the brace. */
  body(children: Node[]): Body | null {
    const from = this.position;
    let open: string;
    let close: string;
    let prefix = '';
    if (this.at('{')) {
      this.position++;
      open = '{';
      close = '}';
    } else {
      const match = this.skip(SPECIAL_BRACE);
      if (!match) return null;
      open = match[0];
      close = Array.from(open, (char) => MIRROR[char] ?? char).reverse().join('');
      prefix = open.slice(0, -1); // commands in here need the prefix too: |◊em{hi}
    }

    const contentFrom = this.position;
    let depth = 0;
    while (this.position < this.text.length) {
      if (this.at(open)) {
        depth++;
        this.position += open.length;
      } else if (this.at(close)) {
        this.position += close.length;
        if (depth === 0) {
          return { from, to: this.position, content: { from: contentFrom, to: this.position - close.length } };
        }
        depth--;
      } else if (this.at(prefix + this.commandChar)) {
        this.position += prefix.length;
        this.commandInText(children);
      } else {
        this.position++;
      }
    }
    this.errors.push({ from, to: contentFrom, message: `Missing closing ${close}` });
    return { from, to: this.position, content: { from: contentFrom, to: this.position } };
  }

  // ------------------------------------------------------------ Racket code

  datumsUntil(close: string, from: number, children: Node[]): Datum[] {
    const datums: Datum[] = [];
    // Inside ◊|...| a bar ends the list, so it cannot be part of a name.
    const barEndsName = close === '|';
    for (;;) {
      this.whitespaceAndComments(children, barEndsName);
      if (this.at(close)) {
        this.position++;
        return datums;
      }
      const datumFrom = this.position;
      if (this.position >= this.text.length || !this.datum(children, barEndsName)) {
        this.errors.push({ from, to: from + 1, message: `Missing closing ${close}` });
        return datums;
      }
      datums.push({ from: datumFrom, to: this.position });
    }
  }

  whitespaceAndComments(children: Node[], barEndsName: boolean): void {
    for (;;) {
      if (/\s/.test(this.text[this.position] ?? '')) {
        this.position++;
      } else if (this.at(';')) {
        this.skip(LINE_COMMENT);
      } else if (this.at(`${this.commandChar};`)) {
        this.command(children);
      } else if (this.at('#|')) {
        this.blockComment();
      } else if (this.at('#;')) {
        this.position += 2;
        this.whitespaceAndComments([], barEndsName);
        if (!this.datum([], barEndsName)) return;
      } else {
        return;
      }
    }
  }

  blockComment(): void {
    const from = this.position;
    this.position += 2;
    let depth = 1;
    while (depth > 0) {
      if (this.position >= this.text.length) {
        this.errors.push({ from, to: from + 2, message: 'Missing closing |#' });
        return;
      }
      if (this.at('#|')) {
        depth++;
        this.position += 2;
      } else if (this.at('|#')) {
        depth--;
        this.position += 2;
      } else {
        this.position++;
      }
    }
  }

  /** Moves past one expression, collecting the commands in it. False if there is none. */
  datum(children: Node[], barEndsName: boolean): boolean {
    const from = this.position;
    if (from >= this.text.length) return false;

    if (this.at(this.commandChar)) {
      this.command(children);
      return true;
    }
    if (this.skip(QUOTE_PREFIX)) {
      this.whitespaceAndComments(children, barEndsName);
      return this.datum(children, barEndsName);
    }
    if (this.skip(STRING_START)) {
      this.string(from);
      return true;
    }
    if (this.skip(CHARACTER)) return true;
    const here = this.skip(HERE_STRING);
    if (here) {
      const end = new RegExp(`^${escapeRegExp(here[1] ?? '')}$`, 'gm');
      end.lastIndex = this.position;
      const match = end.exec(this.text);
      this.position = match ? match.index + match[0].length : this.text.length;
      if (!match) this.errors.push({ from, to: from + 3, message: `Missing end of here string` });
      return true;
    }
    if (this.skip(COMPOUND_PREFIX)?.[0] === '#&') {
      return this.datum(children, barEndsName);
    }
    const close = CLOSERS[this.text[this.position] ?? ''];
    if (close) {
      this.datumsUntil(close, this.position++, children);
      return true;
    }
    return this.atom(barEndsName);
  }

  /** The rest of a string, after its opening quote. */
  string(from: number): void {
    while (this.position < this.text.length) {
      const char = this.text[this.position++];
      if (char === '\\') this.position++;
      else if (char === '"') return;
    }
    this.position = this.text.length;
    this.errors.push({ from, to: from + 1, message: 'Missing closing "' });
  }

  /** A name, number, keyword or similar. */
  atom(barEndsName: boolean): boolean {
    const from = this.position;
    if (barEndsName && this.at('|')) {
      this.barred();
      return true;
    }
    while (this.position < this.text.length) {
      const char = this.text[this.position] ?? '';
      if (ATOM_END.test(char)) break;
      if (char === '\\') {
        this.position += 2;
      } else if (char === '|') {
        if (barEndsName) break;
        this.barred();
      } else {
        this.position++;
      }
    }
    this.position = Math.min(this.position, this.text.length);
    return this.position > from;
  }

  /** |any characters| in a name. */
  barred(): void {
    const from = this.position;
    const end = this.text.indexOf('|', from + 1);
    this.position = end < 0 ? this.text.length : end + 1;
    if (end < 0) this.errors.push({ from, to: from + 1, message: 'Missing closing |' });
  }
}

function escapeRegExp(text: string): string {
  return text.replace(/[\\^$.*+?()[\]{}|]/g, '\\$&');
}
