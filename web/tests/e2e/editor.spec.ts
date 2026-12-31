import { access, mkdir, readFile, rm, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { test as base, expect, type FrameLocator, type Locator, type Page } from '@playwright/test';
import { startServer, type TestServer } from '../server';

// Every test gets its own server and project, and fails on any error in the page.
const test = base.extend<{ server: TestServer; app: App }>({
  server: async ({}, provide) => {
    const server = await startServer();
    await provide(server);
    await server.stop();
  },
  app: async ({ page, server }, provide) => {
    const problems: string[] = [];
    page.on('pageerror', (error) => problems.push(error.message));
    await page.goto(`${server.url}/editor`); // as the server prints it, without a slash at the end
    await provide(new App(page));
    expect(problems).toEqual([]);
  },
});

class App {
  readonly editor: Locator;
  /** The details of the selected command. */
  readonly card: Locator;
  readonly output: Locator;
  readonly rendered: FrameLocator;
  readonly saveStatus: Locator;
  readonly files: Locator;
  readonly tabs: Locator;
  /** Shows and hides the files. */
  readonly sideBar: Locator;
  /** What is offered while typing. */
  readonly suggestions: Locator;

  constructor(readonly page: Page) {
    this.editor = page.getByRole('textbox', { name: 'Document text' });
    this.card = page.getByRole('region', { name: /^◊|^Racket code$/ });
    this.output = page.getByRole('region', { name: 'Output' });
    this.rendered = page.frameLocator('iframe[title="Rendered page"]');
    this.saveStatus = page.getByRole('region', { name: 'Editor' }).getByRole('status');
    this.files = page.getByRole('navigation', { name: 'Project files' });
    this.tabs = page.getByRole('group', { name: 'Open documents' });
    this.sideBar = page.getByRole('button', { name: 'Files', exact: true });
    this.suggestions = page.getByRole('listbox', { name: 'Completions' });
  }

  file(name: string): Locator {
    return this.files.getByRole('button', { name, exact: true });
  }

  tab(name: string): Locator {
    return this.tabs.getByRole('button', { name, exact: true });
  }

  async open(...path: string[]) {
    for (const name of path) await this.file(name).click();
    await expect(this.tab(path.at(-1) ?? '')).toHaveAttribute('aria-pressed', 'true');
    await expect(this.editor).toBeVisible();
  }

  /** Lets the editor see what other programs changed next to the project's own files. */
  async lookAgain() {
    const section = this.files.getByRole('button', { name: 'Source files' });
    await section.click();
    await expect(section).toHaveAttribute('aria-expanded', 'false');
    await section.click();
    await expect(section).toHaveAttribute('aria-expanded', 'true');
  }

  /** Opens a file with the page beside it. */
  async openBeside(...path: string[]) {
    await this.open(...path);
    await this.view('Side by side').click();
    await expect(this.view('Side by side')).toHaveAttribute('aria-pressed', 'true');
    await this.sideBar.click(); // it makes room for the page
  }

  view(name: 'Side by side' | 'Output only'): Locator {
    return this.page.getByRole('group', { name: 'View' }).getByRole('button', { name });
  }

  async openSettings() {
    await this.page.getByRole('button', { name: 'Settings' }).click();
  }

  /** Goes to a tab of the open settings. */
  async settings(tab: 'General' | 'Editor' | 'Interface'): Promise<Locator> {
    await this.page.getByRole('tab', { name: tab }).click();
    return this.page.getByRole('tabpanel', { name: tab });
  }

  /** Something in the menu of the whole project. */
  async project(action: string) {
    await this.page.getByLabel(/: the whole project$/).click();
    await this.page.getByRole('button', { name: action, exact: true }).click();
  }

  async showTags() {
    await this.page.getByRole('button', { name: 'Tags', exact: true }).click();
  }

  async openTag(name: string) {
    const list = this.page.getByRole('navigation', { name: 'Tags' });
    if (await list.count() === 0) await this.showTags();
    await list.getByRole('button', { name: new RegExp(`^${name}\\b`) }).click();
  }

  async listUsesBy(name: string) {
    await this.page.getByRole('group', { name: 'List them by' }).getByRole('button', { name }).click();
  }

  /** Clicks on a piece of text in the editor. */
  async clickOn(text: string, nth = 0) {
    await this.editor.getByText(text, { exact: true }).nth(nth).click();
  }

  actions(name: string): Locator {
    return this.files.getByLabel(`Actions for ${name}`);
  }

  async action(name: string, action: string) {
    await this.file(name).hover();
    await this.actions(name).click();
    await this.files.getByRole('button', { name: action }).click();
  }

  /** Puts the cursor at the end of the text. */
  async goToEnd() {
    await this.editor.focus();
    await this.page.keyboard.press('ControlOrMeta+End');
  }

  async newFile() {
    await this.page.getByRole('button', { name: 'New', exact: true }).click();
  }
}

test('shows what a command was given and gave, here and on the page', async ({ app }) => {
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toHaveText('Hello world, see the big example.');

  await app.clickOn('◊link');
  await expect(app.card).toHaveAccessibleName('◊link');
  await expect(app.card.getByLabel('url')).toHaveValue('https://example.org');
  await expect(app.card.getByLabel('#:class')).toHaveValue('fancy');
  await expect(app.card.getByLabel('text')).toHaveValue('the ◊em{big} example');
  await expect(app.card).toContainText('<a href="https://example.org" class="fancy">the <em>big</em> example</a>');
  await expect(app.rendered.locator('a')).toHaveAttribute('data-pollen-rock-selected');

  await app.clickOn('◊em', 1);
  await expect(app.card).toHaveAccessibleName('◊em');
  await expect(app.card.getByLabel('text')).toHaveValue('big');
  await app.card.getByRole('button', { name: 'Close' }).click();
  await expect(app.card).toHaveCount(0);
});

test('can be clicked while the details of a command unfold', async ({ app }) => {
  await app.open('index.html.pm');
  // So slowly that they are still closed
  await app.page.evaluate(() => {
    const animate = Element.prototype.animate; // eslint-disable-line @typescript-eslint/unbound-method -- called with an element below
    Element.prototype.animate = function (frames) { return animate.call(this, frames, { duration: 600_000 }); };
  });
  await app.clickOn('◊link');
  await app.card.getByRole('button', { name: 'Close' }).click({ timeout: 5000 });
  await expect(app.card).toHaveCount(0);
});

test('changes a command through its details', async ({ app, server }) => {
  await app.openBeside('index.html.pm');
  await app.clickOn('◊link');
  await app.card.getByLabel('#:class').click();
  await app.page.keyboard.press('ControlOrMeta+a');
  await app.page.keyboard.type('say "hi"');
  await expect(app.card.getByLabel('#:class')).toHaveValue('say "hi"');
  await expect(app.editor).toContainText('#:class "say \\"hi\\""');
  await expect(app.rendered.locator('a')).toHaveClass('say "hi"');
  await app.card.getByLabel('#:class').fill('');
  await expect(app.rendered.locator('a')).toHaveClass('plain');
  expect(await readFile(join(server.root, 'index.html.pm'), 'utf8')).toContain('◊link["https://example.org"]{the');
});

test('selects the command that made what is clicked on the page', async ({ app }) => {
  await app.openBeside('index.html.pm');
  await app.rendered.locator('a').click({ position: { x: 3, y: 5 } });
  await expect(app.card).toHaveAccessibleName('◊link');
  await app.view('Output only').click();
  await expect(app.editor).toHaveCount(0);
  await app.rendered.getByText('world').click();
  await expect(app.card).toHaveAccessibleName('◊em');
  await app.card.getByLabel('text').fill('moon');
  await expect(app.rendered.locator('article')).toContainText('Hello moon');
});

test('saves, runs and previews what is typed', async ({ app, server }) => {
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();
  await app.goToEnd();
  await app.page.keyboard.type('New @em{words');
  await expect(app.rendered.locator('article')).toContainText('New words');
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(join(server.root, 'index.html.pm'), 'utf8')).toContain('\nNew ◊em{words}');
});

test('offers past uses while typing, and shows them on the page', async ({ app }) => {
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();
  await app.goToEnd();
  await app.page.keyboard.type('@lin');
  const use = app.suggestions.getByRole('option', { name: '◊link["https://example.org" #:class "fancy"]' });
  await expect(use).toBeVisible();
  const draft = app.page.frameLocator('iframe[title="Page with the suggestion"]');
  await expect(draft.locator('[data-pollen-rock-example] a')).toHaveText('the big example');

  await use.click();
  await expect(app.editor).toContainText('◊link["https://example.org" #:class "fancy"]{the ◊em{big} example}.◊link["https://example.org"');
  await expect(app.rendered.locator('a')).toHaveCount(2);
});

test('colours any language, whatever its tags contain', async ({ app, server }) => {
  await writeFile(join(server.root, 'tool.py.pp'), '#lang pollen\n\na = ◊(string-append "it" "\'s")\n◊when/splice[#t]{if a: pass}\nb = "text"\n');
  await app.lookAgain();
  await app.open('tool.py.pp');
  // With the quote in the first line, the rest would be a string
  await expect(app.editor.locator('.host-keyword')).toHaveText(['if', 'pass']);
  await expect(app.editor.locator('.host-string').last()).toHaveText('"text"');
  // A suffix that nothing knows is still a text to edit
  await writeFile(join(server.root, 'a.unknown.pp'), '#lang pollen\n\nx');
  await app.lookAgain();
  await app.open('a.unknown.pp');
  await app.goToEnd();
  await app.page.keyboard.type(' y');
  await expect(app.editor).toContainText('x y');
});

test('writes Markdown with tags', async ({ app, server }) => {
  const setup = join(server.root, 'pollen.rkt');
  await writeFile(setup, `${await readFile(setup, 'utf8')}\n(define (key . xs) (format "<kbd>~a</kbd>" (apply string-append xs)))\n`);
  await writeFile(join(server.root, 'keys.html.pmd'), '#lang pollen\n\n## Keys\n\nPress ◊key{Enter} **now**.\n\n- ◊em{a}\n');
  await app.page.reload();
  await app.openBeside('keys.html.pmd');
  await expect(app.rendered.locator('h2')).toHaveText('Keys');
  await expect(app.editor.locator('.host-heading', { hasText: 'Keys' })).toBeVisible();

  // Between the page and the source, as in other pages
  await app.rendered.locator('kbd').click();
  await expect(app.card).toHaveAccessibleName('◊key');
  await expect(app.card).toContainText('<kbd>Enter</kbd>');
  await expect(app.rendered.locator('kbd')).toHaveAttribute('data-pollen-rock-selected');

  // Pollen makes text of this one, which nobody expects
  await app.clickOn('◊em');
  await expect(app.card).toContainText('Here a tag has to return Markdown or HTML');
  await app.card.getByRole('button', { name: 'Close' }).click();

  const draft = app.page.frameLocator('iframe[title="Page with the suggestion"]');
  await app.goToEnd();
  await app.page.keyboard.type('\nOr @ke');
  await expect(app.suggestions.getByRole('option', { name: '◊key{Enter}' })).toBeVisible();
  await expect(draft.locator('[data-pollen-rock-example] kbd')).toHaveText('Enter');
  await expect(draft.locator('strong')).toHaveText('now');
  await app.page.keyboard.press('Escape');

  await app.clickOn('◊key');
  await app.card.getByRole('button', { name: /^\d+ uses?$/ }).click();
  const result = app.page.locator('iframe[title="Result"]').first().contentFrame();
  await expect(result.locator('[data-pollen-rock-example] kbd')).toHaveText('Enter');
  await expect(result.locator('h2')).toBeHidden();
});

test('types the command character for @, and @ for @@', async ({ app }) => {
  await app.open('index.html.pm');
  await app.goToEnd();
  await app.page.keyboard.type('me@@example.org @em');
  await expect(app.editor).toContainText('me@example.org ◊em');
});

test('puts a command around the words that are selected', async ({ app }) => {
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();
  await app.goToEnd();
  const { keyboard } = app.page;
  await keyboard.type('\n\nfirst second ');
  for (let i = 0; i < 'second '.length; i++) await keyboard.press('Shift+ArrowLeft');
  await keyboard.type('@');
  await expect(app.editor).toContainText('first ◊{second}');
  await keyboard.type('e');
  const draft = app.page.frameLocator('iframe[title="Page with the suggestion"]');
  await expect(draft.locator('[data-pollen-rock-example] em')).toHaveText('second');
  await app.suggestions.getByRole('option', { name: /^◊em / }).click();
  await keyboard.type('!'); // after it, not instead of the words
  await expect(app.editor).toContainText('first ◊em{second}!');

  await keyboard.press('Shift+Home');
  await keyboard.type('◊');
  await expect(app.editor).toContainText('◊{first ◊em{second}!}');
  await keyboard.press('ControlOrMeta+z');
  await expect(app.editor).not.toContainText('◊{first');
  await expect(app.editor).toContainText('first ◊em{second}!');
});

test('replaces an example that is offered, and values in code', async ({ app }) => {
  await app.open('index.html.pm');
  await app.goToEnd();
  const { keyboard } = app.page;
  const selected = () => app.page.evaluate(() => getSelection()?.toString());
  await keyboard.type('\n\n@em');
  await app.suggestions.getByRole('option', { name: /^◊em\{/ }).first().click();
  await expect.poll(selected).toMatch(/^\w+$/); // the words of the example
  await keyboard.type('@');
  await expect(app.editor).toContainText('◊em{◊}');

  await app.editor.getByText('fancy').dblclick();
  await expect.poll(selected).toBe('fancy');
  await keyboard.type('@');
  await expect(app.editor).toContainText('#:class "◊"');
});

test('steps through the calls of a command that runs more than once', async ({ app }) => {
  await app.open('features.html.pm');
  await app.clickOn('◊em', 0); // inside ◊twice
  await expect(app.card).toContainText('Call 1 of 2');
  await app.card.getByRole('button', { name: 'Next call' }).click();
  await expect(app.card).toContainText('Call 2 of 2');

  await app.clickOn('◊twice');
  await expect(app.card).toContainText('No function was called here');
});

test('explains what went wrong, and where', async ({ app }) => {
  await app.openBeside('unclosed.html.pm');
  await expect(app.output.getByRole('alert')).toContainText('missing closing');
  await expect(app.editor.locator('.pr-error').first()).toBeVisible();
  await app.output.getByRole('button', { name: 'Go to line 3' }).click();
  await expect(app.editor).toBeFocused();

  await app.open('fails.html.pm');
  await app.clickOn('◊boom');
  await expect(app.card.getByRole('alert')).toContainText('went wrong');
  await expect(app.editor.locator('.pr-error')).toHaveText('◊boom');

  await app.project('Project server');
  const activity = app.page.getByRole('region', { name: 'Activity' });
  await expect(activity).toContainText('fails.html.pm: boom: went wrong');
  await activity.getByRole('button', { name: 'Open unclosed.html.pm' }).click();
  await expect(app.editor).toContainText('never closed');
});

test('stays usable while a document runs forever', async ({ app }) => {
  await app.openBeside('endless.html.pm');
  await app.clickOn('◊em');
  await expect(app.card).toContainText('<em>before</em>');
  await app.open('index.html.pm');
  await expect(app.rendered.locator('article')).toContainText('Hello world');
});

test('keeps undo and place in files that stay open', async ({ app }) => {
  await app.openBeside('index.html.pm');
  await app.goToEnd();
  await app.page.keyboard.type('END');
  await app.open('notes', 'plain.txt');
  await expect(app.rendered.locator('article')).toContainText('END'); // still beside it
  await app.tab('index.html.pm').click();
  await expect(app.editor).toContainText('END');
  await app.page.keyboard.press('ControlOrMeta+z');
  await expect(app.editor).not.toContainText('END');
  await app.tabs.getByRole('button', { name: 'Close index.html.pm' }).click();
  await expect(app.editor).toHaveText('Just text.');
});

test('does not claim that there is no tag function, only that it found none', async ({ app }) => {
  await app.openTag('undefined-tag');
  await expect(app.page.getByRole('main')).toContainText('No tag function found in this project');
});

test('shows a use of a tag next to its result, where one can try a change', async ({ app, server }) => {
  await app.openTag('link');
  const main = app.page.getByRole('main');
  await expect(main.getByRole('heading', { level: 1 })).toHaveText('◊link');
  await expect(main.getByRole('heading', { name: '1 use in 1 file' })).toBeVisible();
  const source = main.getByRole('textbox', { name: 'Source' });
  await expect(source).toHaveValue(/fancy/); // the first in the list, which nobody had to pick
  await expect(main.getByRole('button', { name: /fancy/ })).toHaveAttribute('aria-pressed', 'true');
  const example = app.page.locator('iframe[title="Result"]').contentFrame().locator('[data-pollen-rock-example]');
  await expect(example.locator('a.fancy')).toBeVisible();

  const back = main.getByRole('button', { name: 'Put it back' });
  await expect(back).toHaveCount(0);
  await source.fill('◊link["x"]{mine}');
  await expect(example.locator('a.plain')).toHaveText('mine');
  await expect(main).toContainText('Changed here only.');
  await main.getByRole('button', { name: 'X-expression' }).click();
  await expect(main).toContainText('(a ((href "x") (class "plain")) "mine")');
  await source.fill('◊link{}');
  await expect(main.getByRole('alert')).toContainText('arity mismatch');
  await back.click();
  await expect(source).toHaveValue(/fancy/);
  await expect(main).toContainText('(class "fancy")');
  await expect(back).toHaveCount(0);
  expect(await readFile(join(server.root, 'index.html.pm'), 'utf8')).not.toContain('mine');

  await main.getByRole('button', { name: /^pollen.rkt, line/ }).click();
  await expect(app.editor).toContainText('small project for the tests');
});

test('lists every use of a tag by file, and goes to each', async ({ app, server }) => {
  const notes = (from: number, to: number) => Array.from({ length: to - from }, (_, i) => `◊note{number ${String(from + i)}}\n`).join('');
  await writeFile(join(server.root, 'many.html.pm'), `#lang pollen\n\n${notes(0, 122)}`);
  await writeFile(join(server.root, 'notes', 'more.html.pm'), `#lang pollen\n\n${notes(122, 125)}◊note{number 3}\n`);
  await app.lookAgain();
  await app.file('notes').click();
  await expect(app.file('more.html.pm')).toBeVisible();
  await app.openTag('note');
  const main = app.page.getByRole('main');
  const uses = main.getByRole('row').filter({ has: app.page.getByRole('button', { name: /^◊note/ }) });
  await expect(main.getByRole('heading', { name: '128 uses in 3 files' })).toBeVisible(); // with the two of features.html.pm
  await expect(uses).toHaveCount(8);
  await main.getByRole('button', { name: 'Show 100 more uses' }).click();
  await expect(uses).toHaveCount(108);
  await main.getByRole('button', { name: 'Show all 128 uses' }).click();
  await expect(uses).toHaveCount(128);
  await expect(main.getByRole('button', { name: /^Show (all|100)/ })).toHaveCount(0);
  // Each file has its name once
  expect(await main.getByRole('button', { name: /\.pm$/ }).allTextContents()).toEqual(['features.html.pm', 'many.html.pm', 'notes/more.html.pm']);

  const source = main.getByRole('textbox', { name: 'Source' });
  await source.fill('◊note{mine}');
  await uses.filter({ hasText: 'number 122' }).click();
  await expect(source).toHaveValue('◊note{number 122}');
  await main.getByRole('button', { name: '◊note{number 3}' }).last().press('Enter');
  await expect(source).toHaveValue('◊note{number 3}');
  await expect(main.getByRole('button', { pressed: true, name: /^◊note/ })).toHaveCount(1); // and not the same text in another file
  await main.getByRole('button', { name: 'Show fewer' }).click();
  await expect(uses).toHaveCount(8);
  await expect(source).toHaveValue('◊note{number 3}');

  await main.getByRole('button', { name: 'Show 100 more uses' }).click();
  await main.getByRole('button', { name: 'Show all 128 uses' }).click();
  await main.getByRole('button', { name: 'notes/more.html.pm, line 5', exact: true }).click();
  await expect(app.tab('more.html.pm')).toHaveAttribute('aria-pressed', 'true');
  await expect(app.editor).toBeFocused();
  await app.page.keyboard.type('Here'); // in place of what it went to
  await expect(app.editor).toContainText('◊note{number 123}Here');
});

test('groups the uses of a tag by the arguments they give, in the same columns', async ({ app, server }) => {
  await writeFile(join(server.root, 'links.html.pm'), '#lang pollen\n\n◊link["a"]{one}\n◊link["b"]{two}\n◊link["c"]\n');
  await app.lookAgain();
  await app.openTag('link');
  const main = app.page.getByRole('main');
  const headings = main.getByRole('columnheader');
  await expect(headings).toHaveText(['url', 'text', 'File', 'Line']);
  await expect(main.getByRole('rowheader')).toHaveText(['With url and text 2 uses', 'With url, #:class "fancy" and text 1 use', 'With url only 1 use']);
  await expect(main.getByRole('row').filter({ hasText: '"c"' }).getByRole('cell')).toHaveText(['"c"', '', 'links.html.pm', '5']);

  await app.listUsesBy('file');
  await expect(headings).toHaveText(['File', 'Line', 'url', 'text']);
  await expect(main.getByRole('rowheader')).toHaveCount(0);
});

test('lists every value of an argument, with all its places', async ({ app, server }) => {
  const notes = Array.from({ length: 30 }, (_, i) => `◊note{value ${String(i)}}\n`).join('');
  await writeFile(join(server.root, 'many.html.pm'), `#lang pollen\n\n${notes}◊note{${'long '.repeat(60)}}\n${'◊note{value 7}\n'.repeat(104)}◊note{}\n`);
  await app.lookAgain();
  await app.openTag('note');
  const main = app.page.getByRole('main');
  await app.listUsesBy('text');
  const values = main.getByRole('row').filter({ has: app.page.getByRole('button', { name: /^◊note/ }) });
  await expect(values).toHaveCount(8);
  await expect(values.first()).toContainText('value 7×105');
  await expect(values.nth(1)).toContainText('empty');
  await main.getByRole('button', { name: 'Show all 34 values' }).click(); // with "a" and "b" of features.html.pm
  await expect(values).toHaveCount(34);
  await expect(values.filter({ hasText: 'long long' })).toHaveCount(1);

  const lines = values.first().getByRole('button', { name: /, line/ });
  await expect(lines).toHaveText(['10', '34', '35']);
  await values.first().getByRole('button', { name: 'Show 100 more uses' }).click();
  await expect(lines).toHaveCount(103);
  await values.first().getByRole('button', { name: 'Show all 105 uses' }).click();
  await expect(lines).toHaveCount(105);
  await lines.first().click();
  await expect(app.editor).toBeFocused();
  await app.page.keyboard.type('Here');
  await expect(app.editor).toContainText('◊note{value 6}Here◊note{value 8}');
});

test('keeps the use at hand in the same place, whatever is picked', async ({ app, server }) => {
  await writeFile(join(server.root, 'many.html.pm'), `#lang pollen\n\n${'◊tall{line}\n'.repeat(40)}◊tall{${'◊em{high}\n\n'.repeat(40)}}\n`);
  await app.lookAgain();
  await app.openTag('tall');
  const main = app.page.getByRole('main');
  await main.getByRole('button', { name: 'Show all 41 uses' }).click();
  const last = main.getByRole('button', { name: /^◊tall\{◊em/ });
  await last.scrollIntoViewIfNeeded();
  const before = await last.boundingBox();
  await last.click();
  await expect(app.page.locator('iframe[title="Result"]').contentFrame().locator('[data-pollen-rock-example]')).toContainText('high');
  expect(await last.boundingBox()).toEqual(before);
  expect((await main.getByRole('region', { name: 'The use you picked' }).boundingBox())?.y).toBe((await app.page.locator('.tag').boundingBox())?.y); // no row above it
  await expect(main.getByRole('textbox', { name: 'Source' })).toBeInViewport();
});

test('says so when a tag shows nothing where it is written', async ({ app, server }) => {
  await writeFile(join(server.root, 'title.html.pm'), '#lang pollen\n\n◊title{Hidden}');
  await app.lookAgain();
  await app.openTag('title');
  const nothing = app.page.getByText('Shows nothing where it is written.');
  await expect(nothing).toBeVisible();
  await app.page.getByRole('button', { name: 'HTML', exact: true }).click();
  await expect(app.page.getByRole('main')).toContainText('<title>Hidden</title>');
  await app.page.getByRole('button', { name: 'On the page' }).click();
  await app.page.getByRole('textbox', { name: 'Source' }).fill('◊em{seen}');
  await expect(nothing).toHaveCount(0);
});

test('resets the cache and restarts the server', async ({ app }) => {
  await app.openBeside('index.html.pm');
  await app.project('Project server');
  await app.page.getByRole('main').getByRole('button', { name: 'Reset cache and restart' }).click();
  const activity = app.page.getByRole('region', { name: 'Activity' });
  await expect(activity).toContainText('Server restarted');
  await expect(app.page.getByRole('heading', { name: 'Server is running' })).toBeVisible();
  await app.tab('index.html.pm').click();
  await app.goToEnd();
  await app.page.keyboard.type('Afterwards');
  await expect(app.rendered.locator('article')).toContainText('Afterwards');
});

test('renders all pages, and lists those with problems', async ({ app, server }) => {
  for (const name of ['endless', 'hungry', 'slow']) await rm(join(server.root, `${name}.html.pm`));
  await app.project('Project server');
  await app.page.getByRole('main').getByRole('button', { name: 'Render project', exact: true }).click();
  const rendering = app.page.getByRole('region', { name: 'Rendering' });
  await expect(rendering.getByRole('status')).toHaveText('3 pages of 9 with problems:');
  await expect(rendering).toContainText('boom: went wrong');
  await rendering.getByRole('button', { name: 'fails.html.pm' }).click();
  await expect(app.editor).toContainText('boom');
});

// Pollen's cache knows nothing of a file that a page reads, or of what pollen.rkt requires
test('renders all pages without what Pollen saved', async ({ app, server }) => {
  for (const name of ['endless', 'hungry', 'slow']) await rm(join(server.root, `${name}.html.pm`));
  const write = async (which: string) => {
    await writeFile(join(server.root, 'data.txt'), `${which} text`);
    await writeFile(join(server.root, 'names.rkt'), `#lang racket/base\n(provide name)\n(define name "${which} name")`);
  };
  const output = () => readFile(join(server.root, 'data.html'), 'utf8');
  const code = join(server.root, 'pollen.rkt');
  await writeFile(code, `${await readFile(code, 'utf8')}\n(require "names.rkt")\n(define (named) name)`);
  await writeFile(join(server.root, 'data.html.pm'), '#lang pollen\n◊(require racket/file)◊(file->string "data.txt"), ◊(named)');
  await write('First');
  await app.project('Project server');
  const activity = app.page.getByRole('region', { name: 'Activity' }).getByText(/^Rendered 10 pages/);
  const render = (name: string) => app.page.getByRole('main').getByRole('button', { name, exact: true }).click();

  await render('Render project');
  await expect(activity).toHaveCount(1);
  expect(await output()).toContain('First text, First name');

  await write('Second');
  await render('Render project');
  await expect(activity).toHaveCount(2);
  expect(await output()).toContain('First text, First name');

  await render('Reset cache and render project');
  await expect(activity).toHaveCount(3);
  expect(await output()).toContain('Second text, Second name');
});

test('finds files, tags and commands', async ({ app }) => {
  await expect(app.file('index.html.pm')).toBeVisible(); // keys work from then on
  const find = async (query: string) => {
    await app.page.keyboard.press('ControlOrMeta+k');
    await app.page.getByRole('combobox', { name: 'Find a file, tag or command' }).fill(query);
    await app.page.keyboard.press('Enter');
  };
  await find('features');
  await expect(app.editor).toContainText('a local value');
  await find('only output');
  await expect(app.editor).toHaveCount(0);
  await find('link');
  await expect(app.page.getByRole('main').getByRole('heading', { level: 1 })).toHaveText('◊link');
  await app.page.keyboard.press('ControlOrMeta+k');
  await app.page.keyboard.type('notes/pl');
  await app.page.getByRole('option', { name: 'plain.txt notes' }).click();
  await expect(app.editor).toHaveText('Just text.');
});

test('asks what to do when the file changed on disk', async ({ app, server }) => {
  const path = join(server.root, 'index.html.pm');
  await app.open('index.html.pm');
  await expect(app.editor).toContainText('Hello');
  await writeFile(path, '#lang pollen\n\nTheirs'); // which nobody hears of until the save
  await app.editor.click();
  await app.page.keyboard.press('ControlOrMeta+a');
  await app.page.keyboard.type('#lang pollen\n\nMine');
  const keep = app.page.getByRole('button', { name: 'Keep my version' });
  await expect(keep).toBeVisible();
  await expect(app.saveStatus).toHaveText('Not saved');
  expect(await readFile(path, 'utf8')).toContain('Theirs');

  await keep.click();
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(path, 'utf8')).toBe('#lang pollen\n\nMine');

  await writeFile(path, '#lang pollen\n\nTheirs again');
  await app.page.keyboard.press('Tab'); // focus may be on the button that went away
  await app.goToEnd();
  await app.page.keyboard.type(', and more of it');
  await app.page.getByRole('button', { name: 'Load the version on disk' }).click();
  await expect(app.editor).toContainText('Theirs again');
  await expect(app.saveStatus).toHaveText('Saved');

  // Nothing is lost: what was typed is one step back
  await app.editor.focus();
  await app.page.keyboard.press('ControlOrMeta+z');
  await expect(app.editor).toContainText('Mine, and more of it');
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(path, 'utf8')).toBe('#lang pollen\n\nMine, and more of it');
});

test('saves at once with the keyboard', async ({ app, server }) => {
  await app.open('notes', 'plain.txt');
  await expect(app.output).toHaveCount(0); // not a Pollen document
  await app.editor.click();
  await app.page.keyboard.type('Now: ');
  await app.page.keyboard.press('ControlOrMeta+s');
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(join(server.root, 'notes/plain.txt'), 'utf8')).toContain('Now: ');
});

test('says in the title of the window what is open', async ({ app, page }) => {
  await expect(page).toHaveTitle('Pollen Rock');
  await app.open('index.html.pm');
  await expect(page).toHaveTitle('index.html.pm – Pollen Rock');
  await app.showTags();
  await expect(page).toHaveTitle('Tags – Pollen Rock');
  await page.goBack();
  await expect(page).toHaveTitle('index.html.pm – Pollen Rock');
});

test('creates a file and types into it', async ({ app, server }) => {
  await app.open('notes', 'plain.txt');
  await app.newFile();
  const dialog = app.page.getByRole('dialog', { name: 'New file' });
  await expect(dialog.getByRole('combobox', { name: 'Folder' })).toHaveValue('notes');
  await expect(dialog.getByRole('textbox', { name: 'Name' })).toBeFocused();
  await expect(dialog.getByRole('radio', { name: /^Markdown \.pmd/ })).toBeVisible();
  await app.page.keyboard.type('today');
  await expect(dialog).toContainText('Makes notes/today.html.pm, which renders to notes/today.html.');
  await app.page.keyboard.press('Enter');
  await expect(app.file('today.html.pm')).toBeVisible();
  await expect(app.editor).toBeFocused();
  await app.page.keyboard.type('It is @em{sunny}.');
  await app.view('Side by side').click();
  await expect(app.rendered.locator('body')).toContainText('It is sunny.');
  expect(await readFile(join(server.root, 'notes/today.html.pm'), 'utf8')).toBe('#lang pollen\n\nIt is ◊em{sunny}.');
});

test('begins a page like the others in its folder', async ({ app, page, server }) => {
  await mkdir(join(server.root, 'posts'));
  for (const [name, day, title] of [['on-writing', '2020-01-02', 'On Writing'], ['on-reading', '2021-01-02', 'On Reading'], ['plain', '2019-01-02', 'Plain']] as const) {
    await writeFile(join(server.root, 'posts', `${name}.html.pmd`), `#lang pollen\n\n◊h1{${title}}\n◊p{${day}}\n◊h2{${title}}\n◊h3{}\n◊h4{${title}}\n\nWords`);
  }
  await app.lookAgain();
  await app.file('posts').click();
  await app.newFile();
  const dialog = page.getByRole('dialog', { name: 'New file' });
  const name = dialog.getByRole('textbox', { name: 'Name' });
  await expect(name).toBeFocused();
  await expect(name).toHaveAttribute('placeholder', 'Words for ◊h1, or a file name');
  await expect(dialog.getByRole('radio', { name: /^Markdown/ })).toBeChecked(); // as the others are
  await page.keyboard.type('On Tabs');
  await expect(dialog).toContainText('Makes posts/on-tabs.html.pmd');
  await expect(dialog).toContainText(/◊h1\{On Tabs\}\s◊p\{\d{4}-\d\d-\d\d\}\s◊h2\{\}/);
  await dialog.getByRole('radio', { name: /^Racket/ }).check();
  await expect(dialog.getByRole('checkbox')).toHaveCount(0);
  await dialog.getByRole('radio', { name: /^Markdown/ }).check();
  await name.press('Enter');

  await expect(app.editor).toBeFocused();
  await page.keyboard.type('And ◊em{more}');
  await page.keyboard.press('Tab');
  await page.keyboard.press('Shift+Tab');
  await page.keyboard.type('!');
  await page.keyboard.press('Tab');
  await page.keyboard.type('Last');
  await page.keyboard.press('Tab');
  await page.keyboard.type('The text.');
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(join(server.root, 'posts/on-tabs.html.pmd'), 'utf8'))
    .toMatch(/^#lang pollen\n\n◊h1\{On Tabs\}\n◊p\{\d{4}-\d\d-\d\d\}\n◊h2\{And ◊em\{more\}!\}\n◊h3\{\}\n◊h4\{Last\}\n\nThe text\.$/);
});

test('begins a page empty for who wants no suggestion', async ({ app, page, server }) => {
  await mkdir(join(server.root, 'posts'));
  for (const name of ['one', 'two']) await writeFile(join(server.root, 'posts', `${name}.html.pm`), `#lang pollen\n\n◊h1{${name}}\n\nWords`);
  await app.lookAgain();
  await app.file('posts').click();
  await app.newFile();
  const dialog = page.getByRole('dialog', { name: 'New file' });
  const name = dialog.getByRole('textbox', { name: 'Name' });
  const suggestion = dialog.getByRole('checkbox', { name: 'Suggested beginning' });
  await name.fill('Three');
  await expect(dialog).toContainText('◊h1{Three}');
  await suggestion.uncheck();
  await expect(dialog).not.toContainText('◊h1{Three}');
  await name.press('Enter');
  await expect(app.file('three.html.pm')).toBeVisible();
  expect(await readFile(join(server.root, 'posts/three.html.pm'), 'utf8')).toBe('#lang pollen\n\n');

  await app.newFile();
  await expect(suggestion).toBeChecked(); // it was for that file only
  await page.keyboard.press('Escape');
  await app.openSettings();
  await page.getByRole('checkbox', { name: 'Suggest a beginning' }).uncheck();
  await page.getByRole('button', { name: 'Done' }).click();
  await app.newFile();
  await expect(name).toBeFocused();
  await page.keyboard.type('Four');
  await expect(dialog).toContainText('Makes posts/four.html.pm');
  await expect(suggestion).toHaveCount(0);
  await page.keyboard.press('Enter');
  await expect(app.file('four.html.pm')).toBeVisible(); // named like the others all the same
  expect(await readFile(join(server.root, 'posts/four.html.pm'), 'utf8')).toBe('#lang pollen\n\n');
});

test('goes on after the number that the name starts with', async ({ app, page, server }) => {
  await mkdir(join(server.root, 'poems'));
  for (const name of ['01-homes', '02-roads']) await writeFile(join(server.root, 'poems', `${name}.poly.pm`), '#lang pollen\n\nWords');
  await app.lookAgain();
  await app.file('poems').click();
  await app.newFile();
  const dialog = page.getByRole('dialog', { name: 'New file' });
  await expect(dialog.getByRole('textbox', { name: 'Name' })).toHaveValue('03-');
  await page.keyboard.type('trains');
  await expect(dialog).toContainText('Makes poems/03-trains.poly.pm');
});

test('names a page after the day where the others are', async ({ app, page, server }) => {
  await mkdir(join(server.root, 'days'));
  for (const day of ['2020-01-02', '2020-01-03']) await writeFile(join(server.root, 'days', `${day}.html.pm`), '#lang pollen\n\nWords');
  await app.lookAgain();
  await app.file('days').click();
  await app.newFile();
  const name = page.getByRole('dialog', { name: 'New file' }).getByRole('textbox', { name: 'Name' });
  await expect(name).toHaveValue(/^\d{4}-\d\d-\d\d$/);
  await page.keyboard.type('other'); // instead of it
  await expect(name).toHaveValue('other');
});

test('creates a template that works', async ({ app }) => {
  await app.newFile();
  const dialog = app.page.getByRole('dialog', { name: 'New file' });
  await dialog.getByRole('radio', { name: 'Folder' }).check();
  await dialog.getByRole('textbox', { name: 'Name' }).fill('letters');
  await dialog.getByRole('button', { name: 'Create folder' }).click();
  await expect(app.file('letters')).toBeVisible();
  for (const [kind, name] of [['Template', 'template'], ['Markup', 'first']] as const) {
    await app.newFile();
    await dialog.getByRole('radio', { name: new RegExp(`^${kind}`) }).check();
    await expect(dialog.getByRole('combobox', { name: 'Folder' })).toHaveValue('letters');
    await dialog.getByRole('textbox', { name: 'Name' }).fill(name);
    await dialog.getByRole('button', { name: 'Create file' }).click();
    await expect(app.editor).toBeFocused();
  }
  await app.page.keyboard.type('Dear reader');
  await app.view('Side by side').click();
  await expect(app.rendered.locator('body')).toHaveText('Dear reader');
  await expect(app.rendered.locator('title')).toHaveJSProperty('textContent', 'letters/first.html');
});

test('renames the open file without losing the place or undo', async ({ app, server }) => {
  await app.openBeside('index.html.pm');
  await app.goToEnd();
  await app.page.keyboard.type('END');
  await app.action('index.html.pm', 'Rename or move');
  await app.page.keyboard.type('home'); // only the name is selected, not .html.pm
  await expect(app.page.getByRole('textbox', { name: 'New name or path' })).toHaveValue('home.html.pm');
  await app.page.keyboard.press('Enter');
  await expect(app.file('home.html.pm')).toBeVisible();
  await expect(app.tab('home.html.pm')).toBeVisible();
  await expect(app.rendered.locator('article')).toContainText('END');
  await expect(app.file('index.html.pm')).toHaveCount(0);

  await app.editor.focus();
  await app.page.keyboard.press('ControlOrMeta+z');
  await expect(app.editor).not.toContainText('END');
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(join(server.root, 'home.html.pm'), 'utf8')).not.toContain('END');
});

test('moves a file by dragging it onto a folder', async ({ app, server }) => {
  await app.openBeside('index.html.pm');
  await app.file('index.html.pm').dragTo(app.file('notes'));
  await expect(app.file('notes')).toHaveAttribute('aria-expanded', 'true');
  await expect(app.rendered.locator('body')).toContainText('Hello');
  await access(join(server.root, 'notes/index.html.pm'));
  await expect(access(join(server.root, 'index.html.pm'))).rejects.toThrow();
});

test('says why a name does not work, and lets you try again', async ({ app }) => {
  const name = app.page.getByRole('textbox', { name: 'Name' });
  await app.newFile();
  await app.page.getByRole('radio', { name: 'Folder' }).check();
  await name.fill('notes');
  await app.page.keyboard.press('Enter');
  await expect(app.page.getByRole('alert')).toHaveText('notes already exists');
  await name.fill('../notes');
  await app.page.getByRole('button', { name: 'Create folder' }).click();
  await expect(app.page.getByRole('alert')).toContainText('not a path inside the project');
  await name.fill('letters');
  await app.page.getByRole('button', { name: 'Create folder' }).click();
  await expect(app.file('letters')).toBeVisible();
  await expect(name).toHaveCount(0);
  await app.newFile();
  await app.page.keyboard.press('Escape');
  await expect(name).toHaveCount(0);
});

test('offers what to do with a file without opening it', async ({ app, server }) => {
  await app.open('index.html.pm');
  const actions = app.actions('features.html.pm');
  await expect(actions).toBeHidden();
  await app.action('features.html.pm', 'Delete');
  await app.page.getByRole('dialog').getByRole('button', { name: 'Delete' }).click();
  await expect(app.file('features.html.pm')).toHaveCount(0);
  await expect(access(join(server.root, 'features.html.pm'))).rejects.toThrow();
  await expect(app.tab('features.html.pm')).toHaveCount(0);
  await expect(app.tab('index.html.pm')).toHaveAttribute('aria-pressed', 'true');

  // The same without a mouse
  const other = app.actions('pollen.rkt');
  await app.page.mouse.move(700, 500);
  await expect(other).toBeHidden();
  await app.file('pollen.rkt').focus();
  await expect(other).toBeVisible();
});

test('deletes after asking', async ({ app, server }) => {
  const path = join(server.root, 'index.html.pm');
  const dialog = app.page.getByRole('dialog', { name: 'Confirm deletion' });
  await app.open('index.html.pm');
  await app.action('index.html.pm', 'Delete');
  await expect(dialog).toContainText('Delete index.html.pm?');
  await dialog.getByRole('button', { name: 'Cancel' }).click();
  await expect(dialog).toHaveCount(0);
  await access(path);

  await app.action('index.html.pm', 'Delete');
  await dialog.getByRole('button', { name: 'Delete' }).click();
  await expect(app.file('index.html.pm')).toHaveCount(0);
  await expect(app.editor).toHaveCount(0);
  await expect(access(path)).rejects.toThrow();
});

test('is at the same place after a reload', async ({ app, page }) => {
  await app.openBeside('at', 'custom.html.pm');
  await expect(app.rendered.locator('body')).toContainText('another character');
  await page.reload();
  await expect(app.tab('custom.html.pm')).toHaveAttribute('aria-pressed', 'true');
  await expect(app.rendered.locator('body')).toContainText('another character');
  await app.view('Side by side').click(); // back to the text alone, which does not run
  await expect(app.file('custom.html.pm')).toBeVisible();
  await page.reload();
  await expect(app.file('custom.html.pm')).toBeVisible(); // in a folder that is unfolded
  await app.clickOn('@em'); // "@" and not "◊" is known without running it
  await expect(page.getByRole('region', { name: '@em' })).toBeVisible();

  await app.openTag('note');
  await page.reload();
  const heading = page.getByRole('main').getByRole('heading', { level: 1 });
  await expect(heading).toHaveText('◊note');
  await page.setViewportSize({ width: 390, height: 844 });
  await page.reload();
  await expect(heading).toBeInViewport(); // and not behind the list of tags
  await expect(page.getByRole('navigation', { name: 'Tags' })).toHaveCount(0);
  await page.setViewportSize({ width: 1280, height: 720 });

  await app.project('Project server');
  await page.reload();
  await expect(page.getByRole('main').getByRole('button', { name: 'Reset cache and restart' })).toBeVisible();
});

test('returns to the last sentence when opened again', async ({ app, page, server }) => {
  const path = join(server.root, 'at', 'long.html.pm');
  const lines = Array.from({ length: 80 }, (_, i) => `Paragraph ${String(i)}`);
  await writeFile(path, `#lang pollen\n\n${lines.join('\n\n')}\n`);
  await app.open('at', 'long.html.pm');
  await app.editor.getByText('Paragraph 3', { exact: true }).click();
  await page.keyboard.press('ControlOrMeta+End');
  await page.keyboard.press('ArrowUp');
  await page.keyboard.press('End');
  await page.goto('about:blank');
  await writeFile(path, `#lang pollen\n\nNew at the top\n\n${lines.join('\n\n')}\n`); // by another program

  await page.goto(`${server.url}/editor`);
  await expect(app.tab('long.html.pm')).toHaveAttribute('aria-pressed', 'true');
  await expect(app.file('long.html.pm')).toBeVisible();
  await expect(app.editor.getByText('Paragraph 79', { exact: true })).toBeInViewport();
  await expect(app.editor).toBeFocused();
  await page.keyboard.type(', and on');
  await expect(app.editor.getByText('Paragraph 79, and on', { exact: true })).toBeVisible();
  await expect(app.saveStatus).toHaveText('Saved');

  // Also in a file that is opened by hand, and by a reload
  await page.reload();
  await expect(app.editor.getByText('Paragraph 79, and on', { exact: true })).toBeInViewport();
  await app.open('index.html.pm');
  await expect(app.editor).toContainText('Hello');
  await page.goto('about:blank');
  await page.goto(`${server.url}/editor`);
  await expect(app.tab('index.html.pm')).toHaveAttribute('aria-pressed', 'true');
  await app.open('at', 'long.html.pm');
  await expect(app.editor.getByText('Paragraph 79, and on', { exact: true })).toBeInViewport();

  // Who closed everything and loads the page again finds it as it was
  await page.getByRole('button', { name: /^Close / }).first().click();
  await page.getByRole('button', { name: /^Close / }).first().click();
  await page.reload();
  await expect(page.getByText('Choose a file to start writing')).toBeVisible();
});

test('goes back and forward', async ({ app, page }) => {
  await app.open('index.html.pm');
  await app.openTag('note');
  const heading = page.getByRole('main').getByRole('heading', { level: 1 });
  await expect(heading).toHaveText('◊note');
  await app.openTag('link');
  await page.goBack();
  await expect(heading).toHaveText('◊note');
  await page.goBack();
  await expect(heading).toHaveText('◊em'); // the most used, which "Tags" had shown first
  await page.goBack();
  await expect(app.editor).toContainText('Hello');

  // A page that is rendered again is no step on the way
  await app.view('Side by side').click();
  await expect(app.rendered.locator('article')).toContainText('Hello');
  await app.goToEnd();
  await page.keyboard.type('\n\nMore');
  await expect(app.rendered.locator('article')).toContainText('More');
  await page.goBack();
  await expect(app.editor).toHaveCount(0);
  await expect(page.getByText('Choose a file to start writing')).toBeVisible();
  await page.goForward();
  await expect(app.editor).toContainText('More');
  await expect(app.rendered.locator('article')).toContainText('More');
});

test('starts as usual from an address that makes no sense', async ({ app, page, server }) => {
  await page.goto(`${server.url}/editor?file=../secret`);
  await expect(app.file('index.html.pm')).toBeVisible();
  await page.goto(`${server.url}/editor?file=gone.html.pm`);
  await expect(page.getByRole('main').getByRole('alert')).toContainText('no such file');
  await app.open('index.html.pm');
  await expect(app.editor).toContainText('Hello');
});

test('remembers settings', async ({ app, server }) => {
  const setting = app.page.getByRole('checkbox', { name: 'Delete the rendered file too' });
  await app.openSettings();
  await expect(setting).toBeChecked();
  await setting.uncheck();
  await app.page.getByRole('tab', { name: 'General' }).focus();
  await app.page.keyboard.press('ArrowLeft'); // around to the last one
  await expect(setting).toBeHidden();
  await app.page.getByLabel('Colours').selectOption('Dark');
  await app.page.reload();
  await expect(app.page.locator('html')).toHaveCSS('color-scheme', 'dark');
  await app.openSettings();
  await expect(setting).not.toBeChecked();
  await app.page.getByRole('button', { name: 'Done' }).click();
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();
  await app.action('index.html.pm', 'Delete');
  await app.page.getByRole('dialog').getByRole('button', { name: 'Delete' }).click();
  await expect(app.editor).toHaveCount(0);
  await access(join(server.root, 'index.html'));
});

test('shows each setting in one row, also on a narrow screen', async ({ app, page }) => {
  await app.openSettings();
  // Compare bounding boxes only after the dialog has finished scaling into view.
  await expect.poll(() => page.getByRole('dialog').evaluate((dialog) => dialog.getAnimations().length)).toBe(0);
  await page.setViewportSize({ width: 390, height: 760 });
  for (const tab of ['General', 'Editor', 'Interface'] as const) {
    const panel = await app.settings(tab);
    const room = await panel.boundingBox();
    for (const control of await panel.locator('input, select').all()) {
      const name = await control.evaluate((element) => element.id);
      const [box, label] = [await control.boundingBox(), await panel.locator(`label[for="${name}"]`).boundingBox()];
      if (!room || !box || !label) throw new Error('a setting is not shown');
      expect(label.x + label.width).toBeLessThanOrEqual(box.x);
      expect(box.x + box.width).toBeLessThanOrEqual(room.x + room.width + 1);
      expect(label.y).toBeLessThan(box.y + box.height);
    }
  }
  const close = page.getByRole('checkbox', { name: 'Close braces and brackets' });
  await app.settings('Editor');
  await expect(close).toBeChecked();
  // By force, because it is the label of the row that gets the click
  await page.getByText('Typing the opening one also types the closing one').click({ force: true });
  await expect(close).not.toBeChecked();
});

test('sets the fonts and the length of lines', async ({ app, server }) => {
  const line = 'Eighty characters, as many people wrap their text by hand, have to fit in a line';
  await writeFile(join(server.root, 'wrapped.html.pm'), `#lang pollen\n\n${line}\n`);
  await app.page.reload();
  await app.open('wrapped.html.pm');
  const text = app.editor.locator('.cm-line', { hasText: 'Eighty' });
  const rows = () => text.evaluate((element) => Math.round(element.getBoundingClientRect().height / parseFloat(getComputedStyle(element).lineHeight)));
  await expect.poll(rows).toBe(1);
  await app.page.setViewportSize({ width: 1440, height: 800 });
  await app.view('Side by side').click();
  await expect(app.output).toBeVisible();
  await expect.poll(rows).toBe(1);
  await app.view('Side by side').click();

  await app.openSettings();
  const editor = await app.settings('Editor');
  const font = editor.getByRole('textbox', { name: 'Font', exact: true });
  const lineLength = editor.getByLabel('Characters in a line', { exact: true });
  await lineLength.fill('79');
  await expect.poll(rows).toBe(2);
  await lineLength.fill('9'); // on the way to 90
  await expect.poll(rows).toBe(2);
  await font.fill('iA Writer Mono');
  await expect(text).toHaveCSS('font-family', /^"?iA Writer Mono"?, "?IBM Plex Mono/);
  const others = await app.settings('Interface');
  await others.getByRole('textbox', { name: 'Font', exact: true }).fill('No such font, Schibsted Grotesk');
  await expect(app.page.locator('body')).toHaveCSS('font-family', /^"?No such font"?, "?Schibsted Grotesk Variable/);

  await app.page.reload();
  await app.openSettings();
  await app.settings('Editor');
  await expect(font).toHaveValue('iA Writer Mono');
  for (const name of ['font', 'characters in a line']) await editor.getByRole('button', { name: `Reset ${name}`, exact: true }).click();
  await expect(editor.getByRole('button', { name: /^Reset/ })).toHaveCount(0);
  await expect(font).toHaveValue(/^IBM Plex Mono, iA Writer Mono/);
  await app.settings('Interface');
  await others.getByRole('button', { name: 'Reset font' }).click();
  await expect(others.getByRole('button', { name: /^Reset/ })).toHaveCount(0);
});

test('sees what other programs changed when a part of the list is unfolded', async ({ app, server }) => {
  const write = (name: string, text: string) => writeFile(join(server.root, name), text);
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();

  await write('brand-new.txt', 'x');
  await app.lookAgain();
  await expect(app.file('brand-new.txt')).toBeVisible();
  await app.file('notes').click();
  await expect(app.file('plain.txt')).toBeVisible();
  await write('notes/newer.txt', 'x');
  await app.file('notes').click();
  await app.file('notes').click();
  await expect(app.file('newer.txt')).toBeVisible();

  // The cursor stays where it is in the text, here at the end
  await app.goToEnd();
  await write('index.html.pm', '#lang pollen\n\nTheirs, and ◊em{more}.');
  await app.lookAgain();
  await expect(app.editor).toContainText('Theirs');
  await expect(app.rendered.locator('article')).toHaveText('Theirs, and more.');
  await app.editor.focus();
  await app.page.keyboard.type(' Mine.');
  await expect(app.rendered.locator('article')).toHaveText('Theirs, and more. Mine.');

  await write('template.html.p', '<html><body><article>New template</article></body></html>');
  await app.lookAgain();
  await expect(app.rendered.locator('article')).toHaveText('New template');
});

test('renders again from what is on disk, beside the text and alone', async ({ app, server }) => {
  const write = (name: string, text: string) => writeFile(join(server.root, name), text);
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toHaveText('Hello world, see the big example.');
  const again = app.output.getByRole('button', { name: 'Render again' });

  await write('template.html.p', '<html><body><article>New template</article></body></html>');
  await again.click();
  await expect(app.rendered.locator('article')).toHaveText('New template');

  // If the page itself was changed, the text follows
  await write('template.html.p', '<html><body><article>◊(->html doc #:splice? #t)</article></body></html>');
  await write('index.html.pm', '#lang pollen\n\nTheirs');
  await app.view('Output only').click();
  await again.click();
  await expect(app.rendered.locator('article')).toHaveText('Theirs');
  await app.view('Side by side').click();
  await expect(app.editor).toContainText('Theirs');
  await expect(app.editor).not.toContainText('Hello');
});

test('has one thing at a time on a narrow screen', async ({ app }) => {
  await app.page.setViewportSize({ width: 390, height: 844 });
  const fits = () => app.page.evaluate(() => document.documentElement.scrollWidth <= window.innerWidth);
  await app.open('index.html.pm');
  await expect(app.files).toHaveCount(0); // out of the way of the text
  await expect(app.view('Side by side')).toHaveCount(0);
  await app.clickOn('◊link');
  await expect(app.card.getByLabel('url')).toBeVisible();
  expect(await fits()).toBe(true);
  await app.view('Output only').click();
  await expect(app.rendered.locator('article')).toBeVisible();
  expect(await fits()).toBe(true);
  await app.sideBar.click();
  await app.openTag('link');
  await expect(app.page.getByRole('textbox', { name: 'Source' })).toBeInViewport();
  expect(await fits()).toBe(true);
  await app.page.getByRole('button', { name: 'All tags' }).click();
  await app.project('Project server');
  await expect(app.page.getByRole('main').getByRole('button', { name: 'Reset cache and restart' })).toBeVisible();
  expect(await fits()).toBe(true);
  await app.sideBar.click();
  await app.newFile();
  const dialog = app.page.getByRole('dialog');
  await expect(dialog.getByRole('button', { name: 'Create file' })).toBeInViewport();
  expect(await dialog.evaluate((element) => element.scrollWidth <= element.clientWidth)).toBe(true);
});

test('writes first, and looks at the page when asked', async ({ app }) => {
  await app.open('index.html.pm');
  const page = app.output;
  await expect(page).toHaveCount(0);

  await app.view('Side by side').click();
  await expect(app.rendered.locator('article')).toBeVisible();
  await expect(app.editor).toBeVisible();
  await expect(app.files).toHaveCount(0);

  await app.view('Output only').click();
  await expect(app.editor).toHaveCount(0);
  await page.getByRole('button', { name: 'Phone' }).click();
  await expect.poll(async () => (await app.page.locator('.sheet').boundingBox())?.width).toBe(390);

  // The one that is on leads back
  await app.view('Output only').click();
  await expect(page).toHaveCount(0);
  await expect(app.files).toBeVisible();
  await expect(app.editor).toBeFocused();
  await app.page.keyboard.press('ControlOrMeta+e');
  await expect(app.editor).toHaveCount(0);
});

test('goes from something on the page to its place in the text', async ({ app }) => {
  await app.open('index.html.pm');
  await app.goToEnd();
  await app.view('Output only').click();
  await app.rendered.locator('a').click({ position: { x: 3, y: 5 } });
  await app.card.getByRole('button', { name: 'Edit in the text' }).click();
  await expect(app.editor).toBeFocused();
  await expect(app.rendered.locator('article')).toBeVisible();
  await app.page.keyboard.type('-doc');
  await expect(app.editor).toContainText('◊link-doc["https://example.org"');
});

test('shows a page and its text together when switching, and says so if it cannot', async ({ app }) => {
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toContainText('Hello');
  await app.open('readme.html.pmd');
  await expect(app.rendered.locator('body')).toContainText('Some markdown');
  await app.tab('index.html.pm').click();
  await expect(app.rendered.locator('article')).toContainText('Hello');
  await app.open('pollen.rkt');
  await expect(app.page.getByText('Output of index.html.pm')).toBeVisible();
  await expect(app.view('Output only')).toHaveCount(0);
});

test('shows each output of a poly source, whatever it is', async ({ app, server }) => {
  const write = (name: string, text: string) => writeFile(join(server.root, 'poly', name), text);
  await mkdir(join(server.root, 'poly'));
  await write('pollen.rkt', `#lang racket/base
(require pollen/setup)
(provide (all-defined-out))
(module setup racket/base (provide (all-defined-out)) (define poly-targets '(html ltx)))
(define (loud . xs) (case (current-poly-target) [(ltx) (string-append "\\\\textbf{" (apply string-append xs) "}")] [else (cons 'strong xs)]))
`);
  await write('template.html.p', '<html><body>◊(->html doc)</body></html>');
  await write('template.ltx.p', '◊(apply string-append (cdr doc))');
  await write('post.poly.pm', '#lang pollen\n\nA ◊loud{word}');
  await app.lookAgain();
  await app.openBeside('poly', 'post.poly.pm');
  await expect(app.rendered.locator('strong')).toHaveText('word');

  const output = app.output;
  const target = output.getByRole('group', { name: 'Target' });
  await expect(target.getByRole('button', { name: 'html' })).toHaveAttribute('aria-pressed', 'true');
  await target.getByRole('button', { name: 'ltx' }).click();
  await expect(output).toContainText('A \\textbf{word}');
  await app.goToEnd();
  await app.page.keyboard.type(' more');
  await expect(output).toContainText('A \\textbf{word} more');
  await app.clickOn('◊loud');
  await expect(app.card).toContainText('\\textbf{word}');

  // Its outputs are there, but nobody edits them
  await access(join(server.root, 'poly/post.html'));
  await access(join(server.root, 'poly/post.ltx'));
  await expect(app.file('template.ltx.p')).toBeVisible();
  await expect(app.file('post.html')).toHaveCount(0);
  await expect(app.file('post.ltx')).toHaveCount(0);
});

test('shows a source written in Racket as code, and what it makes as text', async ({ app, server }) => {
  await writeFile(join(server.root, 'feed.xml.pp'), `#lang racket/base
(provide doc metas)
(define metas (hash))
(define doc "<feed><title>◊em{News}</title></feed>")
`);
  await app.lookAgain();
  await app.openBeside('feed.xml.pp');
  await expect(app.output).toContainText('<feed><title>◊em{News}</title></feed>');
  await expect(app.editor.locator('.pr-keyword')).toHaveText(['provide', 'define', 'define']);
  await expect(app.editor.locator('.pr-string')).toHaveText('"<feed><title>◊em{News}</title></feed>"');
  await expect(app.editor.locator('.pr-open')).toHaveCount(0);
});

test('edits a pagetree, which has no output', async ({ app, server }) => {
  await writeFile(join(server.root, 'index.ptree'), '#lang pollen\n\nindex.html\nfeatures.html\n');
  await app.lookAgain();
  await app.open('index.ptree');
  await expect(app.editor).toContainText('features.html');
  await expect(app.view('Side by side')).toHaveCount(0);
  await expect(app.page.getByRole('alert')).toHaveCount(0);
});

test('shows every character in one typeface, and headings in bold', async ({ app, server }) => {
  const setup = join(server.root, 'pollen.rkt');
  await writeFile(setup, `${await readFile(setup, 'utf8')}\n(define (chapter . xs) (cons 'h2 xs))\n`);
  await writeFile(join(server.root, 'book.html.pm'), '#lang pollen\n\n◊chapter{One}\n\nSome ◊em{words}.\n');
  await app.page.reload();
  await app.openBeside('book.html.pm'); // a tag is known to make a heading once it did
  await expect(app.rendered.locator('h2')).toHaveText('One');
  await app.view('Side by side').click();
  await expect(app.output).toHaveCount(0);
  const heading = app.editor.getByText('One', { exact: true });
  await expect(heading).toHaveCSS('font-weight', '600');
  const line = app.editor.locator('.cm-line', { hasText: 'Some' });
  await expect(line).toHaveText('Some ◊em{words}.');
  for (const text of [heading, line, line.getByText('em', { exact: false }).first()]) {
    await expect(text).toHaveCSS('font-family', /IBM Plex Mono/);
    await expect(text).toHaveCSS('font-size', '16px');
    await expect(text).toHaveCSS('font-style', 'normal');
  }
});

test('closes one file after another at the same place', async ({ app }) => {
  await app.open('index.html.pm');
  await app.open('features.html.pm');
  await app.open('at', 'custom.html.pm');
  await app.open('notes', 'plain.txt');
  const crosses = app.tabs.getByRole('button', { name: /^Close/ });
  await expect(crosses).toHaveCount(4);
  const widths = await app.page.locator('.tab').evaluateAll((tabs) => tabs.map((tab) => tab.getBoundingClientRect().width));
  expect(new Set(widths).size).toBe(1);
  const box = await crosses.nth(1).boundingBox();
  if (!box) throw new Error('no cross');
  // Faster than anyone clicks, so nothing may still be on its way to this place
  await app.page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  for (let i = 0; i < 3; i++) {
    await app.page.mouse.down();
    await app.page.mouse.up();
    await expect(crosses).toHaveCount(3 - i);
    await app.page.evaluate(() => new Promise((drawn) => { requestAnimationFrame(() => requestAnimationFrame(drawn)); }));
  }
  await expect(app.tab('index.html.pm')).toHaveAttribute('aria-pressed', 'true');
});

test('dims all but the paragraph at the cursor', async ({ app }) => {
  await app.open('features.html.pm');
  await app.goToEnd();
  const first = app.editor.locator('.cm-line').first();
  await expect(first).toHaveCSS('opacity', '1');
  const focus = app.page.getByRole('button', { name: 'Focus', exact: true });
  await focus.click();
  await expect(first).toHaveCSS('opacity', '0.35');
  await app.page.reload();
  await app.open('features.html.pm');
  await app.editor.focus();
  await app.page.keyboard.press('ControlOrMeta+Home');
  await expect(first).toHaveCSS('opacity', '1');
  await expect(app.editor.locator('.cm-line').last()).toHaveCSS('opacity', '0.35');
  await app.page.keyboard.press('ControlOrMeta+d');
  await expect(app.editor.locator('.cm-line').last()).toHaveCSS('opacity', '1');
});

test('dims all but the line at the cursor, for those who chose that', async ({ app, server }) => {
  await writeFile(join(server.root, 'lines.html.pm'), '#lang pollen\n\nOne\nTwo\n');
  await app.lookAgain();
  await app.open('lines.html.pm');
  await app.clickOn('Two');
  await app.page.getByRole('button', { name: 'Focus', exact: true }).click();
  const [one, two] = ['One', 'Two'].map((text) => app.editor.locator('.cm-line', { hasText: text }));
  await expect(app.editor.locator('.cm-line').first()).toHaveCSS('opacity', '0.35');
  await expect(one ?? app.editor).toHaveCSS('opacity', '1'); // of the same paragraph
  await app.openSettings();
  await app.page.getByRole('tab', { name: 'Editor' }).click();
  await app.page.getByRole('combobox', { name: 'Focus on' }).selectOption({ label: 'The line, up to a line break' });
  await app.page.getByRole('button', { name: 'Done' }).click();
  await expect(one ?? app.editor).toHaveCSS('opacity', '0.35');
  await expect(two ?? app.editor).toHaveCSS('opacity', '1');
});

test('fills the screen when maximized, for those who chose that', async ({ app, page }) => {
  await app.open('index.html.pm');
  await app.openSettings();
  await page.getByRole('combobox', { name: 'When maximized, it fills' }).selectOption({ label: 'The whole screen' });
  await page.getByRole('button', { name: 'Done' }).click();
  const isFull = () => page.evaluate(() => document.fullscreenElement !== null);
  expect(await isFull()).toBe(false);
  const maximize = page.getByRole('button', { name: 'Maximize editing area' });
  await maximize.click();
  await expect.poll(isFull).toBe(true);
  await expect(app.tabs).toHaveCount(0);

  // As Escape does, which the browser has for itself
  await page.evaluate(() => document.exitFullscreen());
  await expect(app.tabs).toBeVisible();
  await expect(maximize).toHaveAttribute('aria-pressed', 'false');

  await page.keyboard.press('ControlOrMeta+Shift+F');
  await expect.poll(isFull).toBe(true);
  await page.keyboard.press('ControlOrMeta+Shift+F');
  await expect.poll(isFull).toBe(false);
  await expect(app.tabs).toBeVisible();

  // No browser goes back to it by itself
  await maximize.click();
  await expect.poll(isFull).toBe(true);
  await page.reload();
  await expect(app.tabs).toBeVisible();
  await expect(maximize).toHaveAttribute('aria-pressed', 'false');
});

test('leaves only the text when maximized, and brings the rest at the edges', async ({ app }) => {
  await app.open('index.html.pm');
  await app.page.getByRole('button', { name: 'Maximize editing area' }).click();
  await app.page.mouse.move(640, 400);
  await expect(app.tabs).toHaveCount(0);
  await expect(app.files).toHaveCount(0);

  await app.page.getByRole('button', { name: 'Show open documents' }).hover();
  await app.view('Side by side').click(); // stays open, whatever is around it
  await app.page.mouse.move(400, 400);
  await expect(app.tabs).toHaveCount(0);
  await expect(app.rendered.locator('article')).toContainText('Hello');

  // The handle is above the page, and not on it, where it could not be seen
  const handle = app.page.getByRole('button', { name: 'Show open documents' });
  await handle.hover();
  await app.view('Output only').click();
  await app.page.mouse.move(400, 400);
  await expect(app.tabs).toHaveCount(0);
  const [edge, page] = await Promise.all([handle.boundingBox(), app.page.locator('iframe[title="Rendered page"]').boundingBox()]);
  expect(page?.y).toBeGreaterThanOrEqual((edge?.y ?? 0) + (edge?.height ?? Infinity));
  await handle.hover();
  await app.view('Side by side').click();
  await app.page.mouse.move(400, 400);

  await app.page.getByRole('button', { name: 'Show files' }).hover();
  await app.file('features.html.pm').click();
  await app.page.mouse.move(600, 400);
  await expect(app.files).toHaveCount(0);
  await expect(app.editor).toBeVisible();

  // The same without a mouse
  await app.page.keyboard.press('ControlOrMeta+b');
  await expect(app.files).toBeVisible();
  await app.editor.focus();
  await app.page.keyboard.type('Quiet');
  await expect(app.files).toHaveCount(0);
  await app.page.keyboard.press('ControlOrMeta+\\');
  await expect(app.output).toHaveCount(0);
  await app.page.keyboard.press('ControlOrMeta+Shift+F');
  await expect(app.tabs).toBeVisible();
});

test('steps back while someone types', async ({ app }) => {
  await app.open('index.html.pm');
  await app.goToEnd();
  await app.page.mouse.move(600, 400);
  const files = app.page.locator('.sidebar');
  const areShown = async (opacity: '0' | '1') => {
    await expect(files).toHaveCSS('opacity', opacity);
    await expect(app.tabs).toHaveCSS('opacity', opacity);
  };
  await app.page.keyboard.type('Quiet');
  await areShown('0');
  await app.page.mouse.move(620, 420);
  await app.page.mouse.click(640, 440);
  await areShown('0');
  await app.page.mouse.move(640, 20); // the tabs
  await areShown('1');

  await app.page.mouse.move(640, 440);
  await areShown('1');
  await app.page.keyboard.type('!');
  await areShown('0');
  await app.page.mouse.move(100, 440); // the files
  await areShown('1');
});

test('folds the parts of the file list', async ({ app }) => {
  const others = app.files.getByRole('button', { name: 'Other files' });
  await others.click();
  await expect(app.file('pollen.rkt')).toHaveCount(0);
  await expect(app.file('index.html.pm')).toBeVisible();
  await others.click();
  await expect(app.file('pollen.rkt')).toBeVisible();
});

/** Writes down what moves from now on, here and in the page: where, and what of it. */
async function watchMotion(page: Page): Promise<() => Promise<string[]>> {
  await page.evaluate(() => {
    const seen = new Set<string>();
    Object.assign(window, { seen });
    const isKeyframes = (effect: AnimationEffect | null): effect is KeyframeEffect => effect?.constructor.name === 'KeyframeEffect';
    const look = () => {
      const pages = [...document.querySelectorAll('iframe')].flatMap(({ contentDocument }) => contentDocument ?? []);
      for (const { effect } of [document, ...pages].flatMap((one) => one.getAnimations())) {
        if (!isKeyframes(effect)) continue; // instanceof does not know those of a frame
        const { target, pseudoElement } = effect;
        const what = Object.keys(effect.getKeyframes()[0] ?? {})
          .filter((name) => !['offset', 'computedOffset', 'easing', 'composite'].includes(name));
        const where = target?.getAttribute('class') ?? target?.localName ?? '';
        if (where.includes('cm-cursorLayer')) continue; // it blinks
        seen.add(`${where}${pseudoElement ?? ''} ${what.join()} ${target?.textContent.slice(0, 20) ?? ''}`);
      }
      requestAnimationFrame(look);
    };
    look();
  });
  return () => page.evaluate(() => ('seen' in window && window.seen instanceof Set ? [...window.seen].map(String) : []));
}

test('lets files glide when a folder opens', async ({ app, page }) => {
  await app.open('index.html.pm');
  const moved = await watchMotion(page);
  await app.file('at').click();
  await expect.poll(moved).toContainEqual(expect.stringMatching(/^row translate index\.html\.pm/));
  await expect.poll(moved).toContainEqual(expect.stringMatching(/^row opacity/));
  // They end where they belong
  await expect.poll(() => app.files.locator('.row').evaluateAll((rows) => rows.flatMap((row) => row.getAnimations()).length)).toBe(0);
});

test('shows the files at once when the editor opens', async ({ app, page }) => {
  await page.addInitScript(() => {
    const animated: string[] = [];
    Object.assign(window, { animated });
    Element.prototype.animate = function () {
      animated.push(this.className);
      return new Animation();
    };
  });
  await page.reload();
  await expect(app.file('index.html.pm')).toBeVisible();
  expect(await page.evaluate(() => ('animated' in window ? window.animated : null))).toEqual([]);
});

test('shows what is new on the page', async ({ app, page }) => {
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toHaveText('Hello world, see the big example.');
  await app.goToEnd();
  const moved = await watchMotion(page);
  await page.keyboard.type('\n\n◊p{One more line}');
  await expect(app.rendered.locator('article')).toContainText('One more line');
  await expect.poll(moved).toContainEqual(expect.stringMatching(/^p opacity One more line/));
});

test('lets the page follow what is written', async ({ app, page }) => {
  await app.openBeside('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();
  await app.goToEnd();
  const lines = Array.from({ length: 60 }, (_, i) => `◊p{Paragraph ${String(i)} of many}`).join('\n\n');
  await page.keyboard.insertText(`\n\n${lines}\n\n`);
  await expect(app.rendered.getByText('Paragraph 59 of many')).toBeAttached();
  const top = () => app.rendered.locator('html').evaluate((element) => element.scrollTop);
  await app.rendered.locator('html').evaluate((element) => { element.scrollTop = 0; });
  await expect.poll(top).toBe(0);

  await page.keyboard.type('◊p{Written at the end}');
  await expect(app.rendered.getByText('Written at the end')).toBeInViewport();
  const place = await top();
  expect(place).toBeGreaterThan(0);

  // It stays while what is written can be seen
  await page.keyboard.type(' ◊em{and more}');
  await expect(app.rendered.getByText('and more')).toBeInViewport();
  await app.rendered.locator('html').evaluate((element) => { element.scrollTop = 0; });
  await page.keyboard.press('ControlOrMeta+Home');
  await expect.poll(top).toBe(0); // the cursor alone moves nothing
});

test('does not move the text while someone types', async ({ app, page }) => {
  await app.open('index.html.pm');
  await app.goToEnd();
  await expect.poll(() => app.editor.evaluate((text) => text.closest('.editor')?.getAnimations().length)).toBe(0);
  const moved = await watchMotion(page);
  await page.keyboard.type('\n\nOne more line, and ◊em{another} word.');
  await expect(app.saveStatus).toHaveText('Saved');
  expect((await moved()).filter((one) => /^(?:cm-|pr-|editor|ͼ)/.test(one))).toEqual([]);
});

test('moves nothing for those who prefer that', async ({ app, page }) => {
  await page.emulateMedia({ reducedMotion: 'reduce' });
  const moved = await watchMotion(page);
  await app.file('at').click();
  await expect(app.file('custom.html.pm')).toBeVisible();
  await app.openBeside('index.html.pm');
  await app.clickOn('◊link');
  await expect(app.card).toBeVisible();
  await expect(app.rendered.locator('a')).toHaveAttribute('data-pollen-rock-selected');
  await app.openSettings();
  await app.settings('Editor');
  expect(await moved()).toEqual([]);
});

test('has rows in lists of one height, whatever the space between lines', async ({ app, page }) => {
  const height = async () => (await app.file('index.html.pm').boundingBox())?.height;
  await expect(app.file('index.html.pm')).toBeVisible();
  const before = await height();
  await page.evaluate(() => { document.documentElement.style.setProperty('--leading', '1.75'); });
  expect(await height()).toBe(before);
});
