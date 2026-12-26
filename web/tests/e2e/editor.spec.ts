import { access, readFile, writeFile } from 'node:fs/promises';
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
    await page.goto(`${server.url}/next/`);
    await provide(new App(page));
    expect(problems).toEqual([]);
  },
});

class App {
  readonly editor: Locator;
  readonly inspector: Locator;
  readonly rendered: FrameLocator;
  readonly saveStatus: Locator;
  /** The input that asks for a name or path. */
  readonly path: Locator;

  constructor(readonly page: Page) {
    this.editor = page.getByRole('textbox', { name: 'Document text' });
    this.inspector = page.getByRole('region', { name: 'Command inspector' });
    this.rendered = page.frameLocator('iframe[title="Rendered page"]');
    this.saveStatus = page.getByRole('region', { name: 'Editor' }).getByRole('status');
    this.path = page.getByRole('textbox', { name: /path/i });
  }

  async open(...path: string[]) {
    for (const name of path) await this.page.getByRole('button', { name, exact: true }).click();
    await expect(this.page.getByRole('heading', { name: path.join('/') })).toBeVisible();
  }

  /** Clicks on a piece of text in the editor. */
  async clickOn(text: string) {
    await this.editor.getByText(text, { exact: true }).first().click();
  }
}

test('shows the arguments and result of the command at the cursor', async ({ app }) => {
  await app.open('index.html.pm');
  await expect(app.rendered.locator('article')).toHaveText('Hello world, see the big example.');

  await app.clickOn('◊link');
  await expect(app.inspector.getByRole('heading', { level: 2 })).toHaveText('link');
  await expect(app.inspector.getByRole('region', { name: 'Arguments' })).toContainText('"https://example.org"');
  await expect(app.inspector.getByRole('region', { name: 'Arguments' })).toContainText('(em "big")');
  await expect(app.inspector.getByRole('region', { name: 'Arguments' })).toContainText('#:class');
  await expect(app.inspector.getByRole('region', { name: 'Returned' })).toContainText('(class "fancy")');
  await expect(app.inspector.getByRole('region', { name: 'Returned' })).toContainText(
    '<a href="https://example.org" class="fancy">the <em>big</em> example</a>',
  );

  await app.editor.getByText('◊em').nth(1).click();
  await expect(app.inspector.getByRole('heading', { level: 2 })).toHaveText('link › em');
});

test('saves, runs and previews what is typed', async ({ app, server }) => {
  await app.open('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();
  await app.clickOn('◊link');
  await app.page.keyboard.press('ControlOrMeta+End');
  await app.page.keyboard.type('New @em{words}');
  // Before it is saved, the arguments are shown as written
  await expect(app.inspector.getByRole('region', { name: 'Arguments as written' })).toContainText('words');
  await expect(app.inspector.getByRole('region', { name: 'Returned' })).toContainText('(em "words")');
  await expect(app.rendered.locator('article')).toContainText('New words');
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(join(server.root, 'index.html.pm'), 'utf8')).toContain('\nNew ◊em{words}');
});

test('types the command character for @, and @ for @@', async ({ app }) => {
  await app.open('index.html.pm');
  await app.editor.click();
  await app.page.keyboard.press('ControlOrMeta+End');
  await app.page.keyboard.type('me@@example.org @em');
  await expect(app.editor).toContainText('me@example.org ◊em');
});

test('steps through the calls of a command that runs more than once', async ({ app }) => {
  await app.open('features.html.pm');
  await app.clickOn('◊(apply em (for/list ([i 3]) (shout (number->string i))))');
  await expect(app.inspector.getByRole('region', { name: 'Returned' })).toContainText('(strong "2" "!")');

  await app.editor.getByText('◊em').first().click(); // inside ◊twice
  await expect(app.inspector).toContainText('Call 1 of 2');
  await app.inspector.getByRole('button', { name: 'Next call' }).click();
  await expect(app.inspector).toContainText('Call 2 of 2');

  await app.clickOn('◊twice');
  await expect(app.inspector).toContainText('No function was called here');
});

test('explains what went wrong, and where', async ({ app }) => {
  await app.open('unclosed.html.pm');
  await expect(app.page.getByRole('region', { name: 'Preview' }).getByRole('alert')).toContainText('missing closing');
  await expect(app.editor.locator('.pr-error').first()).toBeVisible();

  await app.open('fails.html.pm');
  await app.clickOn('◊boom');
  await expect(app.inspector.getByRole('region', { name: 'Error' })).toContainText('went wrong');
});

test('stays usable while a document runs forever', async ({ app }) => {
  await app.open('endless.html.pm');
  await app.clickOn('◊em');
  await expect(app.inspector.getByRole('region', { name: 'Returned' })).toContainText('(em "before")');
  await app.open('index.html.pm');
  await expect(app.rendered.locator('article')).toContainText('Hello world');
});

test('asks what to do when the file changed on disk', async ({ app, server }) => {
  const path = join(server.root, 'index.html.pm');
  await app.open('index.html.pm');
  await writeFile(path, '#lang pollen\n\nTheirs');
  await app.editor.click();
  await app.page.keyboard.press('ControlOrMeta+a');
  await app.page.keyboard.type('#lang pollen\n\nMine');
  await expect(app.saveStatus).toHaveText('Not saved');
  expect(await readFile(path, 'utf8')).toContain('Theirs');

  await app.page.getByRole('button', { name: 'Keep my version' }).click();
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(path, 'utf8')).toBe('#lang pollen\n\nMine');

  await writeFile(path, '#lang pollen\n\nTheirs again');
  await app.page.keyboard.press('Tab'); // focus may be on the button that went away
  await app.editor.click();
  await app.page.keyboard.type('x');
  await app.page.getByRole('button', { name: 'Load the version on disk' }).click();
  await expect(app.editor).toContainText('Theirs again');
  await expect(app.saveStatus).toHaveText('Saved');
});

test('saves at once with the keyboard', async ({ app, server }) => {
  await app.open('notes', 'plain.txt');
  await expect(app.page.getByRole('region', { name: 'Preview' })).toHaveCount(0); // not a Pollen document
  await app.editor.click();
  await app.page.keyboard.type('Now: ');
  await app.page.keyboard.press('ControlOrMeta+s');
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(join(server.root, 'notes/plain.txt'), 'utf8')).toContain('Now: ');
});

test('creates a file and types into it', async ({ app, server }) => {
  await app.open('notes', 'plain.txt');
  await app.page.getByRole('button', { name: 'New file' }).click();
  await expect(app.path).toHaveValue('notes/');
  await app.page.keyboard.type('today.html.pm');
  await app.page.keyboard.press('Enter');
  await expect(app.page.getByRole('heading', { name: 'notes/today.html.pm' })).toBeVisible();
  await expect(app.editor).toBeFocused();
  await app.page.keyboard.type('It is @em{sunny}.');
  await expect(app.rendered.locator('body')).toContainText('It is sunny.');
  expect(await readFile(join(server.root, 'notes/today.html.pm'), 'utf8')).toBe('#lang pollen\n\nIt is ◊em{sunny}.');
});

test('renames the open file without losing the place or undo', async ({ app, server }) => {
  await app.open('index.html.pm');
  await app.editor.click();
  await app.page.keyboard.press('ControlOrMeta+End');
  await app.page.keyboard.type('END');
  await app.page.getByRole('button', { name: 'Rename' }).click();
  await app.page.keyboard.type('home'); // only the name is selected, not .html.pm
  await expect(app.path).toHaveValue('home.html.pm');
  await app.page.keyboard.press('Enter');
  await expect(app.page.getByRole('heading', { name: 'home.html.pm' })).toBeVisible();
  await expect(app.page.getByRole('heading', { name: 'home.html', exact: true })).toBeVisible(); // the preview
  await expect(app.rendered.locator('article')).toContainText('END');
  await expect(app.page.getByRole('button', { name: 'index.html.pm' })).toHaveCount(0);

  await app.editor.focus();
  await app.page.keyboard.press('ControlOrMeta+z');
  await expect(app.editor).not.toContainText('END');
  await expect(app.saveStatus).toHaveText('Saved');
  expect(await readFile(join(server.root, 'home.html.pm'), 'utf8')).not.toContain('END');
});

test('says why a name does not work, and lets you try again', async ({ app }) => {
  await app.page.getByRole('button', { name: 'New folder' }).click();
  await app.page.keyboard.type('notes');
  await app.page.keyboard.press('Enter');
  await expect(app.page.getByRole('alert')).toHaveText('notes already exists');
  await app.path.fill('../notes');
  await app.page.getByRole('button', { name: 'Create' }).click();
  await expect(app.page.getByRole('alert')).toContainText('not a path inside the project');
  await app.path.fill('letters');
  await app.page.getByRole('button', { name: 'Create' }).click();
  await expect(app.page.getByRole('button', { name: 'letters' })).toBeVisible();
  await expect(app.path).toHaveCount(0);
  await app.page.getByRole('button', { name: 'New folder' }).click();
  await app.page.keyboard.press('Escape');
  await expect(app.path).toHaveCount(0);
});

test('deletes after asking', async ({ app, server }) => {
  const path = join(server.root, 'index.html.pm');
  const form = app.page.getByRole('form', { name: 'Confirm deletion' });
  await app.open('index.html.pm');
  await app.page.getByRole('button', { name: 'Delete' }).click();
  await expect(form).toContainText('Delete index.html.pm?');
  await form.getByRole('button', { name: 'Cancel' }).click();
  await expect(form).toHaveCount(0);
  await access(path);

  await app.page.getByRole('button', { name: 'Delete' }).click();
  await form.getByRole('button', { name: 'Delete' }).click();
  await expect(app.page.getByRole('button', { name: 'index.html.pm' })).toHaveCount(0);
  await expect(app.editor).toHaveCount(0);
  await expect(access(path)).rejects.toThrow();
});

test('remembers whether to delete rendered files', async ({ app, server }) => {
  const setting = app.page.getByRole('checkbox', { name: /deletes the file rendered from it/ });
  await app.page.getByText('Settings').click();
  await expect(setting).toBeChecked();
  await setting.uncheck();
  await app.page.reload();
  await app.page.getByText('Settings').click();
  await expect(setting).not.toBeChecked();
  await app.open('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();
  await app.page.getByRole('button', { name: 'Delete' }).click();
  await app.page.getByRole('form').getByRole('button', { name: 'Delete' }).click();
  await expect(app.editor).toHaveCount(0);
  await access(join(server.root, 'index.html'));
});

test('follows changes made by other programs', async ({ app, server }) => {
  const write = (name: string, text: string) => writeFile(join(server.root, name), text);
  await app.open('index.html.pm');
  await expect(app.rendered.locator('article')).toBeVisible();

  await write('brand-new.txt', 'x');
  await expect(app.page.getByRole('button', { name: 'brand-new.txt' })).toBeVisible();

  // The cursor stays where it is in the text, here at the end
  await app.editor.click();
  await app.page.keyboard.press('ControlOrMeta+End');
  await write('index.html.pm', '#lang pollen\n\nTheirs, and ◊em{more}.');
  await expect(app.editor).toContainText('Theirs');
  await expect(app.rendered.locator('article')).toHaveText('Theirs, and more.');
  await app.page.keyboard.type(' Mine.');
  await expect(app.rendered.locator('article')).toHaveText('Theirs, and more. Mine.');

  await write('template.html.p', '<html><body><article>New template</article></body></html>');
  await expect(app.rendered.locator('article')).toHaveText('New template');
});

test('works on a narrow screen', async ({ app }) => {
  await app.page.setViewportSize({ width: 390, height: 844 });
  await app.open('index.html.pm');
  await app.clickOn('◊link');
  await expect(app.inspector.getByRole('region', { name: 'Arguments' })).toBeVisible();
  const overflow = await app.page.evaluate(() => document.documentElement.scrollWidth > window.innerWidth);
  expect(overflow).toBe(false);
});
