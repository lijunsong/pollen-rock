import { highlightTree, tagHighlighter, tags } from '@lezer/highlight';
import { TreeFragment, type Tree } from '@lezer/common';
import { describe, expect, it } from 'vitest';
import { dialectOf } from '../core/languages';
import { languageAround, languageSupport } from './languages';

const highlighter = tagHighlighter([
  { tag: tags.keyword, class: 'keyword' },
  { tag: tags.propertyName, class: 'property' },
  { tag: tags.string, class: 'string' },
  { tag: tags.comment, class: 'comment' },
  { tag: tags.heading, class: 'heading' },
  { tag: tags.strong, class: 'strong' },
  { tag: tags.monospace, class: 'code' },
  { tag: tags.tagName, class: 'tag' },
]);

async function parserFor(path: string, commandChar = '◊') {
  const support = await languageSupport(path, dialectOf(path, ''), commandChar);
  if (!support) throw new Error(`no language for ${path}`);
  return support.language.parser;
}

async function coloursOf(path: string, text: string, commandChar?: string): Promise<string[]> {
  const found: string[] = [];
  const parser = await parserFor(path, commandChar);
  highlightTree(parser.parse(text), highlighter, (from, to, name) => found.push(`${name} ${text.slice(from, to)}`));
  return found;
}

it('knows any language by the name of the file', () => {
  const paths = ['a.html.pm', 'a.css.pp', 'a_py.pp', 'pollen.rkt', 'a.html.pmd', 'a.yaml.pp', 'Dockerfile.pp', 'a.R', 'A.PY', 'LICENSE', 'a.xyz.pp'];
  expect(paths.map((path) => languageAround(path, dialectOf(path, ''))?.name ?? null)).toEqual([
    null, 'CSS', 'Python', 'Racket', 'Markdown', 'YAML', 'Dockerfile', 'R', 'Python', null, null,
  ]);
});

describe('colours the language around commands as if they were not there', () => {
  // Without that, the quote or brace in each command would spoil the last line
  it.each([
    ['a.css.pp', 'a { color: ◊(f "}"); }\nb { top: 0 }', ['tag a', 'property color', 'keyword ◊(f "}")', 'tag b', 'property top']],
    ['a.js.pp', 'let a = ◊(f "\'");\nlet b = "c";', ['keyword let', 'keyword let', 'string "c"']],
    ['a.py.pp', '◊when[debug]{if a: "b"}\n# ◊c\'s\nif d: pass', ['keyword if', 'string "b"', 'comment # ◊c\'s', 'keyword if', 'keyword pass']],
    ['a.yaml.pp', 'a: ◊(f "\'{")\nb: "c"', ['property a', 'property b', 'string "c"']],
    ['a.toml.pp', 'a = "◊(f "x")"\nb = "c"', ['property a', 'string "◊(f "x")"', 'property b', 'string "c"']],
    ['a.sh.pp', '◊;don\'t\nif x; then', ['keyword if', 'keyword then']],
    ['template.html.p', '<◊|tag|><p class="◊(f "x")">◊(->html doc)</p>', ['tag ◊|tag|', 'tag p', 'property class', 'string "◊(f "x")"', 'tag p']],
    ['a.svg.pp', '<g>◊(if x "<" ">")</g>', ['tag g', 'tag g']],
  ])('%s', async (path, text, expected) => {
    expect((await coloursOf(path, text)).filter((one) => !one.endsWith(' '))).toEqual(expected);
  });

  it('Markdown, also at the start of a line and inside of a tag', async () => {
    const text = '#lang pollen\n\n# A ◊em{b}\n\n◊link["*"]{c **d** `e`} f\n\n◊note{\n## G\n}\n';
    const found = await coloursOf('a.html.pmd', text);
    expect(found).toEqual(['heading # A ◊em{b}', 'strong **d**', 'code e', 'heading ## G']);
  });

  it('with another command character', async () => {
    expect(await coloursOf('a.css.pp', 'a { top: @(f "}") } b { }', '@')).toEqual(['tag a', 'property top', 'keyword @(f "}")', 'tag b']);
  });
});

function shapeOf(tree: Tree): string[] {
  const nodes: string[] = [];
  tree.iterate({ enter: ({ name, from, to }) => { nodes.push(`${name} ${String(from)}-${String(to)}`); } });
  return nodes;
}

it('gives the same while typing as when it starts anew', { timeout: 60_000 }, async () => {
  let seed = 7;
  const random = (below: number) => {
    seed = (seed * 1_103_515_245 + 12_345) % 2_147_483_648;
    return Math.floor((seed / 2_147_483_648) * below);
  };
  const pieces: Record<string, string[]> = {
    'a.css.pp': ['a { top: 1px }\n', 'b { color: ', '◊(f "}")', '}', '; ', '/* c */', '◊when[x]{', '◊d', '{', '"'],
    'a.html.pmd': ['# head\n\n', 'some *text* ', '◊em{', '}', '◊(f 1)', '\n\n', '- item\n', '**', '`', '◊;'],
    'a.py.pp': ['if a:\n', '  b = "c"\n', '◊(f "x")', '◊when[x]{', '}', "'''", '# d\n', '"', '\n'],
  };
  for (const [path, choices] of Object.entries(pieces)) {
    const parser = await parserFor(path);
    const pick = () => choices[random(choices.length)] ?? '';
    let text = Array.from({ length: 150 }, pick).join('');
    let tree = parser.parse(text);
    let fragments = TreeFragment.addTree(tree);
    for (let i = 0; i < 150; i++) {
      const from = random(text.length);
      const to = Math.min(text.length, from + random(3) * random(6));
      const insert = pick();
      text = text.slice(0, from) + insert + text.slice(to);
      fragments = TreeFragment.applyChanges(fragments, [{ fromA: from, toA: to, fromB: from, toB: from + insert.length }]);
      tree = parser.parse(text, fragments);
      fragments = TreeFragment.addTree(tree, fragments);
      expect(shapeOf(tree), `${path} after change ${String(i)}`).toEqual(shapeOf(parser.parse(text)));
    }
  }
});
