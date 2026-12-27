import { execFileSync } from 'node:child_process';
import { chmod, mkdir, readdir, readFile, stat, utimes, writeFile } from 'node:fs/promises';
import { request } from 'node:http';
import { dirname, join } from 'node:path';
import { afterAll, beforeAll, describe, expect, it } from 'vitest';
import { HttpApi } from '../../src/core/api';
import { ApiError } from '../../src/core/errors';
import { ServerControl } from '../../src/core/server';
import { ActivityLog } from '../../src/core/activity';
import { allCommands, parse } from '../../src/core/parser';
import { callsOf, TraceBuilder, type Trace } from '../../src/core/trace';
import { formatValue } from '../../src/core/values';
import type { BuildEvent } from '../../src/protocol/messages';
import { startServer, type TestServer } from '../server';

// Everything here goes through HttpApi, which checks each message from the
// server against protocol/schema.json.

let server: TestServer;
let api: HttpApi;
beforeAll(async () => {
  server = await startServer();
  api = new HttpApi(server.url);
});
afterAll(() => server.stop());

async function build(path: string, target: string | null = null): Promise<{ trace: Trace; events: BuildEvent[] }> {
  const { content } = await api.read(path);
  const builder = new TraceBuilder(content.replaceAll('\r\n', '\n'));
  const events: BuildEvent[] = [];
  for await (const event of api.build(path, target, new AbortController().signal)) {
    events.push(event);
    builder.add(event);
  }
  return { trace: builder.snapshot(), events };
}

function find<T extends BuildEvent['type']>(events: BuildEvent[], type: T) {
  return events.find((event): event is Extract<BuildEvent, { type: T }> => event.type === type);
}

/** What each recorded call was, as "source => result". */
function summary({ text, calls }: Trace): string[] {
  return calls.map(({ span, outcome }) => {
    const result =
      outcome.kind === 'returned' ? outcome.values.map((v) => formatValue(v)).join(' ')
      : outcome.kind === 'raised' ? `raised ${outcome.message}`
      : 'pending';
    return `${text.slice(span.from, span.to)} => ${result}`;
  });
}

const failure = (code: string) => expect.objectContaining({ name: 'ApiError', code }) as unknown;

describe('files', () => {
  it('lists directories', async () => {
    const { entries } = await api.list('');
    expect(entries).toContainEqual({ name: 'notes', kind: 'directory' });
    expect(entries).toContainEqual({ name: 'index.html.pm', kind: 'file' });
    expect((await api.list('notes')).entries).toEqual([{ name: 'plain.txt', kind: 'file' }]);
    await expect(api.list('missing')).rejects.toEqual(failure('not_found'));
  });

  it('creates, reads and changes files', async () => {
    const first = await api.write('notes/new.txt', 'é ◊\n', null);
    expect(await api.read('notes/new.txt')).toEqual({ content: 'é ◊\n', version: first.version, buildable: false });
    await api.write('notes/new.txt', 'two', first.version);
    expect(await readFile(join(server.root, 'notes/new.txt'), 'utf8')).toBe('two');
  });

  it('refuses to overwrite what it has not seen', async () => {
    const { version } = await api.write('notes/contested.txt', 'one', null);
    await expect(api.write('notes/contested.txt', 'x', null)).rejects.toEqual(failure('conflict'));
    await writeFile(join(server.root, 'notes/contested.txt'), 'two'); // within the same second
    await expect(api.write('notes/contested.txt', 'x', version)).rejects.toEqual(failure('conflict'));
    await expect(api.write('notes/gone.txt', 'x', version)).rejects.toEqual(failure('conflict'));
    expect(await readFile(join(server.root, 'notes/contested.txt'), 'utf8')).toBe('two');
  });

  it('lets only one of several simultaneous writers win', async () => {
    const { version } = await api.write('notes/race.txt', 'start', null);
    const results = await Promise.allSettled(
      Array.from({ length: 8 }, (_, i) => api.write('notes/race.txt', `writer ${String(i)}`, version)),
    );
    expect(results.filter(({ status }) => status === 'fulfilled')).toHaveLength(1);
  });

  it('keeps permissions', async () => {
    const path = join(server.root, 'notes/script.sh');
    await writeFile(path, 'one');
    await chmod(path, 0o750);
    const { version } = await api.read('notes/script.sh');
    await api.write('notes/script.sh', 'two', version);
    expect((await stat(path)).mode & 0o777).toBe(0o750);
  });

  it('accepts large files', async () => {
    const content = '◊'.repeat(1_000_000);
    await api.write('notes/large.txt', content, null);
    expect((await api.read('notes/large.txt')).content).toBe(content);
  });

  it('reports files that are not text', async () => {
    await writeFile(join(server.root, 'notes/image.png'), Buffer.from([0x89, 0x50, 0xff, 0x00]));
    await expect(api.read('notes/image.png')).rejects.toEqual(failure('not_text'));
  });

  it('creates directories, moves and deletes', async () => {
    await api.createDirectory('notes/drafts');
    await api.write('notes/drafts/a.txt', 'a', null);
    await api.move('notes/drafts', 'drafts', true);
    await expect(api.move('drafts/a.txt', 'index.html.pm', true)).rejects.toEqual(failure('conflict'));
    expect((await api.read('drafts/a.txt')).content).toBe('a');
    await api.delete('drafts', true);
    await expect(api.list('drafts')).rejects.toEqual(failure('not_found'));
    await expect(api.delete('drafts', true)).rejects.toEqual(failure('not_found'));
  });

  it.each(['../outside', '/etc/hosts', 'notes/../../outside', 'notes//plain.txt', './index.html.pm', 'a\\b', ''])(
    'rejects the path %j',
    async (path) => {
      await expect(api.read(path)).rejects.toEqual(failure('bad_request'));
      await expect(api.write(path, 'x', null)).rejects.toEqual(failure('bad_request'));
      await expect(build(path)).rejects.toEqual(failure('bad_request'));
      await expect(api.createDirectory(path)).rejects.toEqual(failure('bad_request'));
      await expect(api.delete(path, true)).rejects.toEqual(failure('bad_request'));
      await expect(api.move(path, 'inside', true)).rejects.toEqual(failure('bad_request'));
      await expect(api.move('index.html.pm', path, true)).rejects.toEqual(failure('bad_request'));
    },
  );
});

describe('requests from elsewhere', () => {
  // fetch does not allow setting these headers
  const send = (path: string, headers: Record<string, string>, body = '{"path":""}') =>
    new Promise<number | undefined>((resolve, reject) => {
      const message = request(
        { host: '127.0.0.1', port: server.port, path, method: 'POST', headers: { 'Content-Type': 'application/json', ...headers } },
        (response) => {
          response.resume();
          resolve(response.statusCode);
        },
      );
      message.on('error', reject);
      message.end(body);
    });
  const host = () => `localhost:${String(server.port)}`;

  it('accepts tools and its own pages', async () => {
    expect(await send('/rpc/project.list', {})).toBe(200);
    expect(await send('/rpc/project.list', { Host: host(), Origin: `http://${host()}`, 'Sec-Fetch-Site': 'same-origin' })).toBe(200);
  });

  it('rejects other sites, for the old API too', async () => {
    const form = { 'Content-Type': 'application/x-www-form-urlencoded', Origin: 'http://evil.example' };
    expect(await send('/rpc/project.list', { Origin: 'http://evil.example' })).toBe(403);
    expect(await send('/rpc/project.list', { Host: 'evil.example' })).toBe(403);
    expect(await send('/rpc/project.list', { 'Sec-Fetch-Site': 'same-site' })).toBe(403);
    expect(await send('/rest/fs/evil.txt', form, 'op=write&data=x&mtime=0')).toBe(403);
    expect(await readdir(server.root)).not.toContain('evil.txt');
  });

  it('rejects encoded paths that leave the project, for the old API too', async () => {
    for (const path of ['/rest/fs/%2e%2e/x', '/rest/fs/..%2Fx', '/%2e%2e/x', '/next/..%2Fx']) {
      expect(await send(path, {})).toBe(403);
    }
  });

  it('does not let the old API move files out of the project', async () => {
    const target = join(dirname(server.root), 'moved-out.txt');
    await send('/rest/fs/notes/plain.txt', { 'Content-Type': 'application/x-www-form-urlencoded' }, `op=mv&data=${target}`);
    expect(await readdir(join(server.root, 'notes'))).toContain('plain.txt');
  });

  it('requires JSON', async () => {
    expect(await send('/rpc/project.list', { 'Content-Type': 'text/plain' })).toBe(400);
    expect(await send('/rpc/project.list', {}, 'not json')).toBe(400);
    expect(await send('/rpc/project.list', {}, '{"path":"","extra":1}')).toBe(400);
    expect(await send('/rpc/no.such.method', {})).toBe(404);
  });
});

describe('document.build', () => {
  it('reports arguments and results, then the preview', async () => {
    const { trace, events } = await build('index.html.pm');
    expect(trace).toMatchObject({ status: 'done', truncated: false });
    expect(find(events, 'config')?.commandChar).toBe('◊');
    expect(find(events, 'preview')?.output).toBe('index.html');
    expect(events[0]).toMatchObject({ type: 'started', version: (await api.read('index.html.pm')).version });
    expect(summary(trace)).toEqual([
      '◊em{world} => (em "world")',
      '◊em{big} => (em "big")',
      '◊link["https://example.org" #:class "fancy"]{the ◊em{big} example} => ' +
        '(a\n ((href "https://example.org") (class "fancy"))\n "the "\n (em "big")\n " example")',
    ]);
    const link = trace.calls.find(({ name }) => name === 'link');
    expect(link?.kwargs).toEqual([{ name: 'class', value: { kind: 'string', text: 'fancy', truncated: false } }]);
    const page = await (await fetch(`${server.url}/index.html?built=1`)).text();
    expect(page).toContain('<article>Hello <em>world</em>, see <a href="https://example.org" class="fancy">');
  });

  it('copes with what Racket allows', async () => {
    const { trace } = await build('features.html.pm');
    expect(trace.error).toBeNull();
    expect(summary(trace)).toEqual([
      '◊undefined-tag{plain} => (undefined-tag "plain")',
      '◊note{a} => (sup "1")',
      '◊note{b} => (sup "2")',
      '◊shout{◊local} => (strong "a local value" "!")',
      '◊em{dup} => (em "dup")', // twice, because the macro copies it
      '◊em{dup} => (em "dup")',
      ...['0', '1', '2'].flatMap((i) => [
        `(number->string i) => "${i}"`,
        `(shout (number->string i)) => (strong "${i}" "!")`,
      ]),
      '(apply em (for/list ([i 3]) (shout (number->string i)))) => (em (strong "0" "!") (strong "1" "!") (strong "2" "!"))',
      '◊em{two\nlines 😀} => (em "two" "\\n" "lines 😀")',
      '◊em{after emoji} => (em "after emoji")',
      '◊em{yes} => (em "yes")',
      '◊em|{literal ◊em{no} |◊em{yes}}| => (em "literal ◊em{no} " (em "yes"))',
    ]);
  });

  it('gives each command in the text its calls', async () => {
    const { trace } = await build('features.html.pm');
    const counts: Record<string, number> = {};
    for (const command of allCommands(parse(trace.text).nodes)) {
      counts[trace.text.slice(command.from, command.to)] = callsOf(trace, command).length;
    }
    expect(counts).toMatchObject({
      '◊em{dup}': 2,
      '◊twice[◊em{dup}]': 0, // a macro
      '◊em{never}': 0, // never reached
      '◊(apply em (for/list ([i 3]) (shout (number->string i))))': 1,
      '◊em{after emoji}': 1,
      '◊local': 0,
    });
  });

  it('does not change what the document produces', async () => {
    for (const name of ['index.html', 'features.html']) {
      const path = `${name}.pm`;
      await build(path);
      const traced = await readFile(join(server.root, name), 'utf8');
      execFileSync('raco', ['pollen', 'render', '-f', path], { cwd: server.root, stdio: 'ignore' });
      expect(await readFile(join(server.root, name), 'utf8')).toBe(traced);
    }
  });

  it('keeps the calls that came before a failure', async () => {
    const { trace, events } = await build('fails.html.pm');
    expect(trace).toMatchObject({ status: 'failed', error: { reason: 'document' } });
    expect(find(events, 'preview')).toBeUndefined();
    expect(summary(trace)).toEqual(['◊em{ok} => (em "ok")', '◊boom{x} => raised boom: went wrong']);
  });

  it('locates syntax errors', async () => {
    const { trace } = await build('unclosed.html.pm');
    expect(trace.error?.message).toContain('missing closing');
    expect(trace.error?.spans.map(({ from }) => from)).toEqual([trace.text.indexOf('◊em')]);
  });

  it('survives (exit)', async () => {
    const { trace } = await build('exits.html.pm');
    expect(trace.error?.message).toContain('(exit)');
  });

  it('counts Windows line breaks as one', async () => {
    const { trace } = await build('windows.html.pm');
    expect(summary(trace)).toEqual(['◊em{line\nbreaks} => (em "line" "\\n" "breaks")', '◊em{more} => (em "more")']);
  });

  it("uses the project's own command character", async () => {
    const { trace, events } = await build('at/custom.html.pm');
    expect(find(events, 'config')?.commandChar).toBe('@');
    expect(summary(trace)).toEqual(['@em{another character} => (em "another character")']);
    expect(allCommands(parse(trace.text, '@').nodes)).toHaveLength(1);
  });

  it('handles preprocessor files', async () => {
    const { trace, events } = await build('style.css.pp');
    expect(trace.status).toBe('done');
    expect(find(events, 'preview')?.output).toBe('style.css');
    expect(summary(trace)).toEqual(['(string-append "dark" "red") => "darkred"']);
  });

  it('never previews an earlier save, however quick', async () => {
    let version: string | null = null;
    for (const word of ['one', 'two', 'three', 'four', 'five']) {
      ({ version } = await api.write('quick.html.pm', `#lang pollen\n\n${word}`, version));
      await build('quick.html.pm');
      expect(await readFile(join(server.root, 'quick.html'), 'utf8')).toContain(`<article>${word}</article>`);
    }
  });

  it('does not preview the page of the file that had the name before', async () => {
    await api.write('first.html.pm', '#lang pollen\n\nfirst', null);
    await api.write('second.html.pm', '#lang pollen\n\nsecond', null);
    await utimes(join(server.root, 'first.html.pm'), 1e9, 1e9); // as after a git checkout
    await utimes(join(server.root, 'second.html.pm'), 1e9, 1e9);
    await build('first.html.pm');
    await api.delete('first.html.pm', true);
    await api.move('second.html.pm', 'first.html.pm', true);
    await build('first.html.pm');
    expect(await readFile(join(server.root, 'first.html'), 'utf8')).toContain('<article>second</article>');
  });

  it('can delete the rendered file with its source', async () => {
    await api.write('page.html.pm', '#lang pollen\n\npage', null);
    await build('page.html.pm');
    await api.move('page.html.pm', 'renamed.html.pm', false);
    expect(await readdir(server.root)).toContain('page.html');
    await build('renamed.html.pm');
    await api.delete('renamed.html.pm', true);
    expect(await readdir(server.root)).not.toContain('renamed.html');
  });

  it('refuses other files', async () => {
    await expect(build('notes/plain.txt')).rejects.toEqual(failure('not_buildable'));
    await expect(build('missing.html.pm')).rejects.toBeInstanceOf(ApiError);
  });

  it('notices a changed pollen.rkt', async () => {
    await mkdir(join(server.root, 'sub'));
    let version: string | null = null;
    const write = async (tag: string) => {
      const code = `#lang racket/base\n(provide t)\n(define (t . xs) \`(${tag} ,@xs))\n`;
      ({ version } = await api.write('sub/pollen.rkt', code, version));
    };
    await writeFile(join(server.root, 'sub/x.html.pm'), '#lang pollen\n\n◊t{x}');
    await write('one');
    expect(summary((await build('sub/x.html.pm')).trace)).toEqual(['◊t{x} => (one "x")']);
    await write('two');
    expect(summary((await build('sub/x.html.pm')).trace)).toEqual(['◊t{x} => (two "x")']);
    expect(await (await fetch(`${server.url}/sub/x.html?built=2`)).text()).toContain('<two>x</two>');
  });
});

describe('project.watch', () => {
  it('reports changes, whoever makes them, until the client leaves', async () => {
    const controller = new AbortController();
    const seen: string[] = [];
    const watching = (async () => {
      for await (const event of api.watch(controller.signal)) {
        if (event.type === 'ready') seen.push('ready');
        else seen.push(...event.added.map((p) => `+${p}`), ...event.modified.map((p) => `~${p}`), ...event.removed.map((p) => `-${p}`));
      }
    })();
    const reported = (change: string) => expect.poll(() => seen, { timeout: 5000 }).toContain(change);
    await reported('ready');
    await writeFile(join(server.root, 'watched.txt'), 'one');
    await reported('+watched.txt');
    await writeFile(join(server.root, 'watched.txt'), 'two');
    await reported('~watched.txt');
    await api.delete('watched.txt', false);
    await reported('-watched.txt');
    controller.abort();
    await expect(watching).rejects.toMatchObject({ name: 'AbortError' });
  });
});

describe('limits', () => {
  const workers = () => {
    const out = execFileSync('ps', ['-axo', 'ppid=,command='], { encoding: 'utf8' });
    return out.split('\n').filter((line) => line.trim().startsWith(`${String(server.process.pid)} `)).length;
  };
  const noWorkersLeft = () => expect.poll(workers, { timeout: 8000 }).toBe(0);

  it('sends events as they happen', async () => {
    const times: number[] = [];
    for await (const event of api.build('slow.html.pm', null, new AbortController().signal)) {
      if (event.type === 'return') times.push(performance.now());
    }
    expect((times[1] ?? 0) - (times[0] ?? 0)).toBeGreaterThan(900);
  });

  it('stops a document that never ends', async () => {
    const { trace } = await build('endless.html.pm');
    expect(trace).toMatchObject({ status: 'failed', truncated: true, error: { reason: 'time_limit' } });
    expect(trace.calls.length).toBe(2000);
    await noWorkersLeft();
  });

  it('stops a document that takes too much memory', async () => {
    const { trace } = await build('hungry.html.pm');
    expect(trace.error?.reason).toBe('crashed');
  });

  it('stops working when the client leaves', async () => {
    const controller = new AbortController();
    const reading = (async () => {
      for await (const event of api.build('endless.html.pm', null, controller.signal)) {
        if (event.type === 'call') controller.abort();
      }
    })();
    await expect(reading).rejects.toMatchObject({ name: 'AbortError' });
    await noWorkersLeft();
    expect((await api.list('')).entries.length).toBeGreaterThan(0); // the server is fine
  });
});

describe('previewing', () => {
  it('renders text that is not saved, with an example in it', async () => {
    const before = await readdir(server.root);
    const text = '#lang pollen\n\n😀 Hi .';
    const preview = (source: string) =>
      api.preview({ path: 'index.html.pm', text, example: { source, at: Array.from(text).length - 1, inline: true } });
    const { html, value, error } = await preview('◊em{there}');
    expect(error).toBeNull();
    expect(html).toContain('😀 Hi <span data-pollen-rock-example=""><em>there</em></span>.');
    expect(value && formatValue(value)).toBe('(em "there")');
    expect(await preview('◊boom{}')).toEqual({ html: null, value: null, error: 'boom: went wrong' });
    expect((await readdir(server.root)).filter((name) => name !== 'compiled')).toEqual(before.filter((name) => name !== 'compiled'));
  });
});

describe('the server itself', () => {
  it('hands over all sources', async () => {
    const { files } = await api.sources();
    expect(files.map(({ path }) => path)).toEqual(expect.arrayContaining(['pollen.rkt', 'at/pollen.rkt', 'template.html.p']));
    expect(files.map(({ path }) => path)).not.toContain('notes/plain.txt');
  });

  // Rendering at the same time fails now and then while the project's code is not loaded yet
  it('renders the files that a page asks for one after another', async () => {
    const own = await startServer();
    try {
      const log = join(own.root, 'log');
      const names = ['a.txt', 'b.txt', 'c.txt'];
      for (const name of names) {
        await writeFile(join(own.root, `${name}.pp`), `#lang pollen
          ◊(define (log what) (with-output-to-file "${log}" #:exists 'append (λ () (display what))))
          ◊(begin (log "<") (sleep 0.1) (log ">"))`);
      }
      const answers = await Promise.all(names.map((name) => fetch(`${own.url}/${name}`)));
      expect(answers.map(({ status }) => status)).toEqual([200, 200, 200]);
      expect(await readFile(log, 'utf8')).toMatch(/^(<>)+$/);
    } finally {
      await own.stop();
    }
  });

  it('cleans, restarts and goes on as before', async () => {
    const own = await startServer();
    try {
      const control = new ServerControl(new HttpApi(own.url), new ActivityLog());
      expect(await control.check()).toBe(true);
      const { startedAt } = control.state.get();
      expect(await control.clean()).toBe(true);
      expect(await control.restart()).toBe(true);
      expect(control.state.get().startedAt).toBeGreaterThan(startedAt ?? Infinity);
      expect((await new HttpApi(own.url).read('index.html.pm')).content).toContain('Hello');
    } finally {
      await own.stop();
    }
  });
});
