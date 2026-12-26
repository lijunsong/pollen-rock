import { execFileSync } from 'node:child_process';
import { readdirSync, readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { describe, expect, it } from 'vitest';
import { allCommands, parse } from '../../src/core/parser';
import { rangeToSpan, type Span } from '../../src/core/positions';
import { reportedSpan } from '../../src/core/trace';

// Compares our parser with the reader Pollen uses.

const valid = [
  'plain text',
  '◊em{hi}',
  '◊em{hi} and ◊strong{there}',
  '◊em{a ◊b{c ◊d{e}} f}',
  '◊em{balanced {braces} inside}',
  '◊em{}',
  '◊em[]',
  '◊em[1 2]{three}',
  '◊em["]" #\\] #\\( #\\space #\\a]{x}',
  '◊em[#:class "x" #:id \'y]{z}',
  '◊em[(list 1 (list 2)) [3] {4}]',
  '◊em[; a comment ]\n 1]{x}',
  '◊em[#| ] #| nested |# ] |# 1]{x}',
  '◊em[#;(skip me) 1]{x}',
  '◊em[◊b{in code} (f ◊c{deeper})]{x}',
  '◊(define x 1)',
  '◊(f "a)b" ◊em{x})',
  '◊(f x){not a body?}',
  '◊name and ◊name. or ◊name, then',
  '◊name;',
  '◊a-b/c:d*{x}',
  '◊1{x}',
  '◊em {not a body}',
  '◊em[1] {not a body}',
  '◊foo{x}',
  '◊em[a|b c|d]{x}',
  '◊em[#"bytes" #rx"[}]" #px"\\\\d" #(1 2) #hash((a . 1)) #&5]{x}',
  '◊em[`(a ,b ,@c)]{x}',
  "◊'em{x}",
  '◊`(a ,b)',
  "◊#'em{x}",
  '◊{just ◊em{text}}',
  '◊[1 2]',
  '◊[1 2]{x}',
  '◊em|{a } b { ◊no{x} |◊yes{y}}|',
  '◊em|{a |{nested}| b}|',
  '◊em|<<{a }| b |<<◊yes{y}}>>|',
  '◊em|--{x}--|',
  '◊em|-[{x}]-|',
  '◊"a string with ◊em{no command}" ◊em{x}',
  '◊|x| ◊|(f ◊em{x}) y| ◊em{z}',
  '◊;{block ◊em{x} comment} ◊em{y}',
  '◊; line ◊em{x}\n◊em{y}',
  '◊em{a ◊; line }\n b}',
  '◊em{line\nbreaks\n\n  indented}',
  '😀 ◊em{😀 x} ◊em["😀"]{y}',
  '◊em{unicode é ◊tagé{x}}',
  '◊foo◊bar{x}',
  '◊em[#<<END\n]}\nEND\n]{x}',
  '◊em[#\\u03BB #\\x41 #\\newline #\\]]{x}',
  '◊em[1.5 1/2 -3 +inf.0 #t #false #xFF]{x}',
  '◊em[(a . b)]{x}',
  '◊"text"{body} ◊"text"',
  '◊em[1 ◊;{gone} 2 ◊; gone too\n]{x}',
  '◊(a|b c|d |e f|g)',
  '◊`|x| ◊,|(f y)|{not a body}',
];

const invalid = ['◊em{never closed', '◊em[1 2', '◊(f x', '◊ em{x}', 'ends with ◊', '◊em["open]{x}', '◊em|{x}', '◊em[)]{x}'];

const site = fileURLToPath(new URL('../../fixtures/site/', import.meta.url));
const documents = readdirSync(site)
  .filter((name) => name.endsWith('.html.pm') && name !== 'unclosed.html.pm')
  .map((name) => readFileSync(site + name, 'utf8').replaceAll('\r\n', '\n').replace(/^#lang pollen/, ''));

interface ReaderCommand {
  range: [number, number];
  datums: number | null;
  body: boolean;
}

function readWithPollen(texts: string[]): (ReaderCommand[] | { error: string })[] {
  const script = fileURLToPath(new URL('reader.rkt', import.meta.url));
  const output = execFileSync('racket', [script], { input: JSON.stringify(texts), encoding: 'utf8', maxBuffer: 1e9 });
  return JSON.parse(output) as (ReaderCommand[] | { error: string })[];
}

/** What each parser found, in the same form and order. */
function compare(text: string, theirs: ReaderCommand[]) {
  const line = (span: Span | null, datums: number | null, body: boolean) =>
    `${text.slice(span?.from, span?.to)} @${String(span?.from)} ${String(datums)} ${String(body)}`;
  const toSpan = rangeToSpan(text);
  const { nodes, errors } = parse(text);
  return {
    errors: errors.map(({ message }) => message),
    ours: allCommands(nodes)
      .map((command) => line(reportedSpan(command), command.datums?.length ?? null, command.body !== null))
      .sort(),
    theirs: theirs.map(({ range, datums, body }) => line(toSpan(range), datums, body)).sort(),
  };
}

describe('agrees with Pollen on', () => {
  const texts = [...valid, ...documents];
  const expected = readWithPollen(texts);
  it.each(texts.map((text, index) => [text, index] as const))('%j', (text, index) => {
    const read = expected[index];
    if (!Array.isArray(read)) throw new Error(`Pollen rejects this: ${read?.error ?? ''}`);
    const { ours, theirs, errors } = compare(text, read);
    expect(errors).toEqual([]);
    expect(ours).toEqual(theirs);
  });
});

describe('reports an error where Pollen does', () => {
  const expected = readWithPollen(invalid);
  it.each(invalid.map((text, index) => [text, index] as const))('%j', (text, index) => {
    expect(expected[index]).toHaveProperty('error');
    expect(parse(text).errors.length).toBeGreaterThan(0);
  });
});

// Random combinations of the characters that matter, to find what the lists
// above do not think of. Seeded, so that a failure can be repeated.
describe('agrees with Pollen on random text', () => {
  const pieces = [
    '◊', '◊', '◊em', '◊em{', '{', '}', '[', ']', '(', ')', '|', '|{', '}|', '|<{', '}>|', ';', '"', "'", '`', ',', '@',
    '#', '\\', '#;', '#|', '|#', ' ', '\n', 'a', 'b', '1', '#:k', '#\\', '😀', '.',
  ];
  const random = randomNumbers(20261225);
  const texts = Array.from({ length: 20_000 }, () =>
    Array.from({ length: 2 + (random() % 9) }, () => pieces[random() % pieces.length] ?? '').join(''),
  )
    // In ◊◊em the reader marks both commands on one object, losing the inner mark.
    .filter((text) => !/◊(#?['`,]@?)*\|?◊/.test(text));
  const expected = readWithPollen(texts);

  it('finds the same commands', () => {
    const different: object[] = [];
    let accepted = 0;
    texts.forEach((text, index) => {
      const read = expected[index];
      if (!Array.isArray(read)) return; // where Pollen gives up, we may guess
      accepted++;
      const { ours, theirs, errors } = compare(text, read);
      if (errors.length > 0 || ours.join('\n') !== theirs.join('\n')) different.push({ text, ours, theirs, errors });
    });
    expect(accepted).toBeGreaterThan(1000);
    expect(different).toEqual([]);
  });
});

function randomNumbers(seed: number): () => number {
  let state = seed;
  return () => (state = (Math.imul(state, 1103515245) + 12345) & 0x7fffffff) >>> 8;
}
