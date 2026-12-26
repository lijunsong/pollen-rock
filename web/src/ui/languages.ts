import { Language, LanguageDescription, LanguageSupport, StreamLanguage } from '@codemirror/language';
import { languages as known } from '@codemirror/language-data';
import { Parser, type Input, type PartialParse, type Tree, type TreeFragment } from '@lezer/common';
import { hasCommands, hostFile, hostText } from '../core/languages';
import { parse } from '../core/parser';

/** Every language that CodeMirror knows. Each is loaded when a file needs it. */
const LANGUAGES: readonly LanguageDescription[] = [
  LanguageDescription.of({
    name: 'Racket',
    extensions: ['rkt', 'scrbl'],
    // For brackets and indentation; colours come from racketTokens
    load: () => import('@codemirror/legacy-modes/mode/scheme').then(({ scheme }) => new LanguageSupport(StreamLanguage.define(scheme))),
  }),
  LanguageDescription.of({
    name: 'Markdown',
    extensions: ['md', 'markdown'],
    load: () => import('@codemirror/lang-markdown').then(({ markdown }) => markdown({ codeLanguages: known })),
  }),
  ...known,
];

/** The language around the commands of a file, or null if there is none that we know. */
export function languageAround(path: string): LanguageDescription | null {
  const file = hostFile(path);
  if (file === null) return null;
  return LanguageDescription.matchFilename(LANGUAGES, file) ?? LanguageDescription.matchFilename(LANGUAGES, file.toLowerCase());
}

export function describeLanguage(path: string): string {
  if (hostFile(path) === null) return 'Pollen';
  const name = languageAround(path)?.name ?? 'Text';
  return hasCommands(path) ? `${name} with Pollen` : name;
}

/** What CodeMirror needs for a file. A promise if its language was not used before. */
export function languageSupport(path: string, commandChar: string): LanguageSupport | null | Promise<LanguageSupport> {
  const description = languageAround(path);
  if (!description) return null;
  const adapt = (support: LanguageSupport) =>
    hasCommands(path) ? withCommands(support, commandChar, description.name === 'Markdown') : support;
  return description.support ? adapt(description.support) : description.load().then(adapt);
}

/** A language with commands in it. */
function withCommands({ language, support }: LanguageSupport, commandChar: string, isProse: boolean): LanguageSupport {
  const parser = new HostParser(language.parser, commandChar, isProse);
  return new LanguageSupport(new Language(language.data, parser, [], language.name), support);
}

/** Gives the parser of a language the text without the commands. */
class HostParser extends Parser {
  /** What each tree was made from. */
  readonly #seen = new WeakMap<Tree, string>();

  constructor(readonly host: Parser, readonly commandChar: string, readonly isProse: boolean) { super(); }

  createParse(input: Input, fragments: readonly TreeFragment[], ranges: readonly { from: number; to: number }[]): PartialParse {
    const source = input.read(0, input.length);
    const text = hostText(source, parse(source, this.commandChar).nodes, this);
    // One "}" can change what is a command far away from it, where the source did not change
    const unchanged = fragments.filter(({ tree, from, to, offset }) =>
      this.#seen.get(tree)?.slice(from + offset, to + offset) === text.slice(from, to));
    const partial = this.host.startParse(text, unchanged, ranges);
    return {
      advance: () => {
        const tree = partial.advance();
        if (tree) this.#seen.set(tree, text);
        return tree;
      },
      get parsedPos() { return partial.parsedPos; },
      stopAt: (position) => { partial.stopAt(position); },
      get stoppedAt() { return partial.stoppedAt; },
    };
  }
}
