// Makes a large Pollen project for scripts/bench.mjs. The same numbers always give the same files.
import { mkdirSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

const WORDS = `system page write reader index cache server client network packet retry latency queue shard replica commit log
snapshot leader follower quorum clock order event stream batch merge split compact scan filter join group window state machine
proof lemma invariant failure recovery timeout heartbeat lease lock fence token version branch history review design cost`.split(/\s+/);
const TAGS = ['em', 'strong', 'section', 'subsection', 'note', 'link', 'code', 'figure', 'blockquote', 'term', 'todo', 'aside', 'cite', 'math', 'kbd'];

export function makeProject(root, pages) {
  let state = 7;
  const random = (n) => {
    state = (Math.imul(state, 1103515245) + 12345) & 0x7fffffff;
    return (state >>> 8) % n;
  };
  const words = (n) => Array.from({ length: n }, () => WORDS[random(WORDS.length)]).join(' ');
  const write = (path, text) => writeFileSync(join(root, path), text);

  write('pollen.rkt', `#lang racket/base
(require pollen/tag "tags.rkt")
(provide (all-defined-out) (all-from-out "tags.rkt"))
;; The whole page
(define (root . elements) \`(article ,@elements))
`);
  write('tags.rkt', `#lang racket/base
(provide (all-defined-out))
;; A link to another page
(define (link url #:class [class "plain"] . text) \`(a ((href ,url) (class ,class)) ,@text))
;; Code from a file
(define (code #:lang [lang "racket"] . text) \`(pre ((class ,lang)) ,@text))
(define (figure src . caption) \`(figure (img ((src ,src))) (figcaption ,@caption)))
${TAGS.filter((tag) => !['link', 'code', 'figure', 'em', 'strong'].includes(tag)).map((tag) => `(define (${tag} . text) \`(span ((class "${tag}")) ,@text))`).join('\n')}
`);
  write('template.html.p', `<!DOCTYPE html><html><head><meta charset="utf-8"><title>◊(or (select-from-metas 'title metas) "")</title></head><body>◊(->html doc)</body></html>`);

  const command = () => {
    const tag = TAGS[random(TAGS.length)];
    if (tag === 'link') return `◊link["https://example.org/${WORDS[random(WORDS.length)]}/${random(500)}"${random(4) === 0 ? ' #:class "wide"' : ''}]{${words(3)}}`;
    if (tag === 'code') return `◊code[#:lang "${['racket', 'c', 'go'][random(3)]}"]{${words(12)}}`;
    if (tag === 'figure') return `◊figure["img/${WORDS[random(WORDS.length)]}.png"]{${words(5)}}`;
    return `◊${tag}{${words(1 + random(6))}}`;
  };
  for (let i = 0; i < pages; i++) {
    const directory = `part-${String(Math.floor(i / 100)).padStart(3, '0')}`;
    if (i % 100 === 0) mkdirSync(join(root, directory), { recursive: true });
    const paragraphs = Array.from({ length: 12 }, () => `${words(20)} ${command()} ${words(15)} ${command()} ${words(10)}.`);
    write(`${directory}/${String(i).padStart(5, '0')}-${words(2).replace(' ', '-')}.html.pm`,
      `#lang pollen\n\n◊(define-meta title "${words(4)}")\n\n${paragraphs.join('\n\n')}\n`);
  }
}
