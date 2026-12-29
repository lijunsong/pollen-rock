// What the editor costs on a mobile network, measured from outside: a real browser uses the
// real server through a proxy that counts every byte (headers too) and is slow like a phone.
//
//   node scripts/bench.mjs [--pages 10000] [--server path/to/main.rkt] [--rtt 150] [--kbps 1600]
//
// It knows only what is on the screen, so it can compare versions with different protocols.
import { spawn } from 'node:child_process';
import { mkdtempSync, realpathSync, rmSync } from 'node:fs';
import { appendFile } from 'node:fs/promises';
import { connect, createServer } from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { parseArgs } from 'node:util';
import { chromium } from '@playwright/test';
import { makeProject } from './bench-project.mjs';

const { values: options } = parseArgs({
  options: {
    pages: { type: 'string', default: '10000' },
    server: { type: 'string', default: fileURLToPath(new URL('../../pollen-rock/main.rkt', import.meta.url)) },
    rtt: { type: 'string', default: '150' },
    kbps: { type: 'string', default: '1600' },
    port: { type: 'string', default: '8471' },
  },
});
const port = Number(options.port);
const delay = Number(options.rtt) / 2;
const bytesPerMs = Number(options.kbps) / 8;

const root = realpathSync(mkdtempSync(join(tmpdir(), 'pollen-rock-bench-')));
makeProject(root, Number(options.pages));

const server = spawn('racket', [options.server, '--start-dir', root, '-p', String(port)], { stdio: ['ignore', 'ignore', 'inherit'] });
const count = { up: 0, down: 0, connections: 0 };
const open = new Set();
/** When each direction of the link, which all connections share, has sent what it was given. */
const free = { up: 0, down: 0 };
/** Hands bytes on after the time they would take. Takes no more before that, as a real link. */
function relay(from, to, direction) {
  from.on('data', (data) => {
    count[direction] += data.length;
    free[direction] = Math.max(free[direction], performance.now()) + data.length / bytesPerMs;
    const wait = free[direction] - performance.now();
    if (wait > 50) {
      from.pause();
      setTimeout(() => from.resume(), wait - 25);
    }
    setTimeout(() => { if (!to.destroyed) to.write(data); }, wait + delay);
  });
  from.on('close', () => setTimeout(() => to.destroy(), Math.max(0, free[direction] - performance.now()) + delay));
  from.on('error', () => undefined);
}
const proxy = createServer((client) => {
  count.connections++;
  const upstream = connect(port, '127.0.0.1');
  open.add(client).add(upstream);
  client.on('close', () => { open.delete(client); open.delete(upstream); });
  relay(client, upstream, 'up');
  relay(upstream, client, 'down');
});
await new Promise((resolve) => proxy.listen(port + 1, '127.0.0.1', resolve));
for (;;) {
  if (await fetch(`http://127.0.0.1:${port}/editor/`).then(({ ok }) => ok, () => false)) break;
  await new Promise((resolve) => setTimeout(resolve, 100));
}

const browser = await chromium.launch();
const context = await browser.newContext();
const page = await context.newPage();
const results = [];
async function measure(name, action) {
  const before = { ...count };
  const start = performance.now();
  await action();
  const ms = performance.now() - start;
  await new Promise((resolve) => setTimeout(resolve, 1500)); // what comes after belongs to it too
  results.push({ name, ms: Math.round(ms), upKB: (count.up - before.up) / 1024, downKB: (count.down - before.down) / 1024, connections: count.connections - before.connections });
  const { upKB, downKB, connections } = results.at(-1);
  console.log(`${name.padEnd(34)} ${String(Math.round(ms)).padStart(7)} ms  up ${upKB.toFixed(1).padStart(8)} KB  down ${downKB.toFixed(1).padStart(9)} KB  ${connections} connections`);
}

const files = page.getByRole('navigation', { name: 'Project files' });
const file = (name) => files.getByRole('button', { name, exact: true });
const editor = page.getByRole('textbox', { name: 'Document text' });
const status = page.getByRole('region', { name: 'Editor' }).getByRole('status');
const TIMEOUT = { timeout: 1_500_000 };
const load = async () => {
  await page.goto(`http://127.0.0.1:${port + 1}/editor/`, TIMEOUT);
  await file('part-000').waitFor(TIMEOUT);
};
/** As a phone that was locked: the connection breaks, and the page hears that it was hidden. */
const setHidden = (hidden) => page.evaluate((value) => {
  Object.defineProperty(document, 'hidden', { configurable: true, get: () => value });
  document.dispatchEvent(new Event('visibilitychange'));
}, hidden);

/** Someone else, with an editor of their own that is close to the server, makes a file. */
const makeElsewhere = async (path) => {
  const { ok, status } = await fetch(`http://127.0.0.1:${port}/rpc/file.write`, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ path, baseVersion: null, edit: { from: 0, to: 0, insert: 'x' } }),
  });
  if (!ok) throw new Error(`file.write: ${status}`);
};

try {
  await measure('first visit', load);
  await measure('visit again', load);
  await measure('open a folder', async () => {
    await file('part-000').click();
    await files.getByRole('button', { name: /^00000-/ }).first().waitFor(TIMEOUT);
  });
  await measure('open a page', async () => {
    await files.getByRole('button', { name: /^00000-.*pm$/ }).first().click();
    await editor.waitFor(TIMEOUT);
  });
  await measure('type a word, until saved', async () => {
    await editor.focus();
    await page.keyboard.press('ControlOrMeta+End');
    await page.keyboard.type('Another word');
    await page.waitForTimeout(100);
    await status.getByText('Saved').waitFor(TIMEOUT);
  });
  await measure('type a tag, until offered', async () => {
    await page.keyboard.type(' ◊lin');
    await page.getByRole('option').first().waitFor(TIMEOUT);
    await page.keyboard.press('Escape');
  });
  await measure('come back after a broken connection', async () => {
    await setHidden(true);
    for (const socket of open) socket.destroy();
    const name = `new-${Date.now()}.txt`;
    await makeElsewhere(name);
    await setHidden(false);
    await file(name).waitFor(TIMEOUT);
  });
  await measure('see a change by someone else', async () => {
    const name = `other-${Date.now()}.txt`;
    await makeElsewhere(name);
    await file(name).waitFor(TIMEOUT);
  });
  await measure('unfold a list after another program', async () => {
    const name = `program-${Date.now()}.txt`;
    await appendFile(join(root, name), 'x'); // the server does not notice this by itself
    const others = files.getByRole('button', { name: 'Other files' });
    await others.click();
    await others.click();
    await file(name).waitFor(TIMEOUT);
  });
  await measure('30 seconds of nothing', () => page.waitForTimeout(28_500));
  await measure('show the tags', async () => {
    await page.getByRole('button', { name: 'Tags', exact: true }).click();
    await page.locator('iframe[title="Result"][data-ready=true]').first().waitFor(TIMEOUT);
  });
  const total = results.reduce((sum, { upKB, downKB }) => sum + upKB + downKB, 0);
  console.log(`total ${total.toFixed(0)} KB`);
} finally {
  await browser.close();
  proxy.close();
  server.kill();
  for (const socket of open) socket.destroy();
  rmSync(root, { recursive: true, force: true });
}
