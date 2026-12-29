import { execFileSync } from 'node:child_process';
import { chmod, mkdir, readdir, readFile, stat, utimes, writeFile } from 'node:fs/promises';
import { request } from 'node:http';
import { dirname, join } from 'node:path';
import { afterAll, beforeAll, describe, expect, it } from 'vitest';
import { HttpApi, previewUrl } from '../../src/core/api';
import { ApiError } from '../../src/core/errors';
import { ServerControl } from '../../src/core/server';
import { ActivityLog } from '../../src/core/activity';
import { allCommands, parse } from '../../src/core/parser';
import { editBetween } from '../../src/core/positions';
import { ProjectSync, type ProjectState, type View } from '../../src/core/sync';
import { callsOf, traceOf, type Trace } from '../../src/core/trace';
import { formatValue } from '../../src/core/values';
import type { FinishedBuild, ProjectSyncParams } from '../../src/protocol/messages';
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

/** Follows the project until something is so. */
async function until<T>(view: Partial<View>, found: (state: ProjectState) => T | undefined | false, client = api): Promise<T> {
  const sync = new ProjectSync(client);
  const controller = new AbortController();
  sync.look({ directories: [], documents: [], ...view });
  try {
    return await new Promise<T>((resolve) => {
      sync.state.subscribe(() => {
        const answer = found(sync.state.get());
        if (answer !== undefined && answer !== false) resolve(answer);
      });
      void sync.run(controller.signal);
    });
  } finally {
    controller.abort();
  }
}

/** What becomes of a file as it is now. */
async function build(path: string, target: string | null = null): Promise<{ trace: Trace; result: FinishedBuild }> {
  const { content, version } = await api.read(path);
  const result = await until({ documents: [{ path, target, build: true }] }, ({ builds }) => {
    const found = builds.get(path);
    return found?.status === 'done' && found.version === version && found;
  });
  return { trace: traceOf((content ?? '').replaceAll('\r\n', '\n'), result), result };
}

interface Saved {
  readonly content: string;
  readonly version: string;
}

/** Changes a file from what it was, or makes a new one. */
async function write(path: string, content: string, before: Saved | null = null): Promise<Saved> {
  const { version } = await api.write(path, before?.version ?? null, editBetween(before?.content ?? '', content));
  return { content, version };
}

const listed = (directory: string) => until({ directories: [directory] }, ({ view, directories }) =>
  view.directories.includes(directory) && { entries: directories.get(directory) });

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
  it('lists directories, and what each file is', async () => {
    const { entries } = await listed('');
    expect(Object.fromEntries(entries ?? [])).toMatchObject({ notes: 'directory', at: 'sources', 'index.html.pm': 'source', 'pollen.rkt': 'file' });
    expect([...(await listed('notes')).entries ?? []]).toEqual([['plain.txt', 'file']]);
    expect((await listed('missing')).entries).toBeUndefined();
  });

  it('creates, reads and changes files', async () => {
    const first = await write('notes/new.txt', 'é ◊\n😀 two\r\n');
    expect(await api.read('notes/new.txt')).toEqual({ ...first, buildable: false });
    expect(await api.read('notes/new.txt', first.version)).toEqual({ content: null, version: first.version, buildable: false });
    const second = await write('notes/new.txt', 'é ◊\n😁 two\r\nthree', first);
    expect(await readFile(join(server.root, 'notes/new.txt'), 'utf8')).toBe(second.content);
    expect((await api.read('notes/new.txt')).version).toBe(second.version);
  });

  it('refuses to overwrite what it has not seen', async () => {
    const first = await write('notes/contested.txt', 'one');
    await expect(write('notes/contested.txt', 'x')).rejects.toEqual(failure('conflict'));
    await writeFile(join(server.root, 'notes/contested.txt'), 'two'); // within the same second
    await expect(write('notes/contested.txt', 'x', first)).rejects.toEqual(failure('conflict'));
    await expect(write('notes/gone.txt', 'x', first)).rejects.toEqual(failure('conflict'));
    expect(await readFile(join(server.root, 'notes/contested.txt'), 'utf8')).toBe('two');
  });

  it('lets only one of several simultaneous writers win', async () => {
    const start = await write('notes/race.txt', 'start');
    const results = await Promise.allSettled(
      Array.from({ length: 8 }, (_, i) => write('notes/race.txt', `writer ${String(i)}`, start)),
    );
    expect(results.filter(({ status }) => status === 'fulfilled')).toHaveLength(1);
  });

  it('keeps permissions', async () => {
    const path = join(server.root, 'notes/script.sh');
    await writeFile(path, 'one');
    await chmod(path, 0o750);
    const { version } = await api.read('notes/script.sh');
    await write('notes/script.sh', 'two', { content: 'one', version });
    expect((await stat(path)).mode & 0o777).toBe(0o750);
  });

  it('accepts large files', async () => {
    const content = '◊'.repeat(1_000_000);
    await write('notes/large.txt', content);
    expect((await api.read('notes/large.txt')).content).toBe(content);
  });

  it('reports files that are not text', async () => {
    await writeFile(join(server.root, 'notes/image.png'), Buffer.from([0x89, 0x50, 0xff, 0x00]));
    await expect(api.read('notes/image.png')).rejects.toEqual(failure('not_text'));
  });

  it('creates directories, moves and deletes', async () => {
    await api.createDirectory('notes/drafts');
    await write('notes/drafts/a.txt', 'a');
    await api.move('notes/drafts', 'drafts', true);
    await expect(api.move('drafts/a.txt', 'index.html.pm', true)).rejects.toEqual(failure('conflict'));
    expect((await api.read('drafts/a.txt')).content).toBe('a');
    await api.delete('drafts', true);
    expect((await listed('')).entries?.has('drafts')).toBe(false);
    await expect(api.delete('drafts', true)).rejects.toEqual(failure('not_found'));
  });

  it.each(['../outside', '/etc/hosts', 'notes/../../outside', 'notes//plain.txt', './index.html.pm', 'a\\b', ''])(
    'rejects the path %j',
    async (path) => {
      await expect(api.read(path)).rejects.toEqual(failure('bad_request'));
      await expect(write(path, 'x')).rejects.toEqual(failure('bad_request'));
      await expect(api.build(path)).rejects.toEqual(failure('bad_request'));
      const follow = (params: Partial<ProjectSyncParams>) =>
        api.sync({ client: 'x', have: null, directories: [], opened: [], documents: [], ...params }, new AbortController().signal)[Symbol.asyncIterator]().next();
      await expect(follow({ documents: [{ path, target: null, build: true }] })).rejects.toEqual(failure('bad_request'));
      if (path !== '') {
        await expect(follow({ directories: [path] })).rejects.toEqual(failure('bad_request'));
        await expect(follow({ opened: [path] })).rejects.toEqual(failure('bad_request'));
      }
      await expect(api.createDirectory(path)).rejects.toEqual(failure('bad_request'));
      await expect(api.delete(path, true)).rejects.toEqual(failure('bad_request'));
      await expect(api.move(path, 'inside', true)).rejects.toEqual(failure('bad_request'));
      await expect(api.move('index.html.pm', path, true)).rejects.toEqual(failure('bad_request'));
    },
  );
});

describe('requests from elsewhere', () => {
  // fetch does not allow setting these headers
  const send = (path: string, headers: Record<string, string>, body = '{"path":"index.html.pm","known":null}') =>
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
    expect(await send('/rpc/file.read', {})).toBe(200);
    expect(await send('/rpc/file.read', { Host: host(), Origin: `http://${host()}`, 'Sec-Fetch-Site': 'same-origin' })).toBe(200);
  });

  it('rejects other sites, for the old API too', async () => {
    const form = { 'Content-Type': 'application/x-www-form-urlencoded', Origin: 'http://evil.example' };
    expect(await send('/rpc/file.read', { Origin: 'http://evil.example' })).toBe(403);
    expect(await send('/rpc/file.read', { Host: 'evil.example' })).toBe(403);
    expect(await send('/rpc/file.read', { 'Sec-Fetch-Site': 'same-site' })).toBe(403);
    expect(await send('/rest/fs/evil.txt', form, 'op=write&data=x&mtime=0')).toBe(403);
    expect(await readdir(server.root)).not.toContain('evil.txt');
  });

  it('rejects encoded paths that leave the project, for the old API too', async () => {
    for (const path of ['/rest/fs/%2e%2e/x', '/rest/fs/..%2Fx', '/%2e%2e/x', '/editor/..%2Fx']) {
      expect(await send(path, {})).toBe(403);
    }
  });

  it('does not let the old API move files out of the project', async () => {
    const target = join(dirname(server.root), 'moved-out.txt');
    await send('/rest/fs/notes/plain.txt', { 'Content-Type': 'application/x-www-form-urlencoded' }, `op=mv&data=${target}`);
    expect(await readdir(join(server.root, 'notes'))).toContain('plain.txt');
  });

  it('requires JSON', async () => {
    expect(await send('/rpc/file.read', { 'Content-Type': 'text/plain' })).toBe(400);
    expect(await send('/rpc/file.read', {}, 'not json')).toBe(400);
    expect(await send('/rpc/file.read', {}, '{"path":"index.html.pm","known":null,"extra":1}')).toBe(400);
    expect(await send('/rpc/no.such.method', {})).toBe(404);
  });
});

describe('document.build', () => {
  it('reports arguments, results and the output', async () => {
    const { trace, result } = await build('index.html.pm');
    expect(trace).toMatchObject({ status: 'done', truncated: false });
    expect(result).toMatchObject({ commandChar: '◊', targets: [], output: { path: 'index.html' } });
    expect(summary(trace)).toEqual([
      '◊em{world} => (em "world")',
      '◊em{big} => (em "big")',
      '◊link["https://example.org" #:class "fancy"]{the ◊em{big} example} => ' +
        '(a\n ((href "https://example.org") (class "fancy"))\n "the "\n (em "big")\n " example")',
    ]);
    const link = trace.calls.find(({ name }) => name === 'link');
    expect(link?.kwargs).toEqual([{ name: 'class', value: { kind: 'string', text: 'fancy', truncated: false } }]);
    // The browser may keep this for good, as another build has another address
    const answer = await fetch(server.url + previewUrl('index.html', result.output?.version ?? ''));
    expect(answer.headers.get('Cache-Control')).toContain('immutable');
    expect(await answer.text()).toContain('<article>Hello <em>world</em>, see <a href="https://example.org" class="fancy">');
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
    const { trace, result } = await build('fails.html.pm');
    expect(trace.status).toBe('failed');
    expect(result).toMatchObject({ output: null, error: { reason: 'document' } });
    expect(summary(trace)).toEqual(['◊em{ok} => (em "ok")', '◊boom{x} => raised boom: went wrong']);
  });

  it('locates what raised an error', async () => {
    const placeIn = async (name: string, content: string) => {
      await write(name, `#lang pollen\n\n${content}`);
      const { trace } = await build(name);
      return trace.error?.spans.map(({ from, to }) => trace.text.slice(from, to));
    };
    expect(await placeIn('raise-code.html.pm', 'Fine, ◊(car 5)')).toEqual(['◊(car 5)']);
    expect(await placeIn('raise-tag.html.pm', '◊em{a} ◊em{◊boom{a whole chapter}}')).toEqual(['◊boom']);
    expect(await placeIn('raise-inner.html.pm', "◊(map (λ (x) (boom x)) '(1))")).toEqual(['(boom x)']);
    // Nothing in the document raised it
    await write('raises.html.p', '◊(error "in the template")');
    expect(await placeIn('raise-none.html.pm', '◊(define-meta template "raises.html")')).toEqual([]);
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
    const { trace, result } = await build('at/custom.html.pm');
    expect(result.commandChar).toBe('@');
    expect(summary(trace)).toEqual(['@em{another character} => (em "another character")']);
    expect(allCommands(parse(trace.text, '@').nodes)).toHaveLength(1);
  });

  it('handles preprocessor files', async () => {
    const { trace, result } = await build('style.css.pp');
    expect(trace.status).toBe('done');
    expect(result.output?.path).toBe('style.css');
    expect(summary(trace)).toEqual(['(string-append "dark" "red") => "darkred"']);
  });

  it('never previews an earlier save, however quick', async () => {
    let saved: Saved | null = null;
    for (const word of ['one', 'two', 'three', 'four', 'five']) {
      saved = await write('quick.html.pm', `#lang pollen\n\n${word}`, saved);
      await build('quick.html.pm');
      expect(await readFile(join(server.root, 'quick.html'), 'utf8')).toContain(`<article>${word}</article>`);
    }
  });

  it('does not preview the page of the file that had the name before', async () => {
    await write('first.html.pm', '#lang pollen\n\nfirst');
    await write('second.html.pm', '#lang pollen\n\nsecond');
    await utimes(join(server.root, 'first.html.pm'), 1e9, 1e9); // as after a git checkout
    await utimes(join(server.root, 'second.html.pm'), 1e9, 1e9);
    await build('first.html.pm');
    await api.delete('first.html.pm', true);
    await api.move('second.html.pm', 'first.html.pm', true);
    await build('first.html.pm');
    expect(await readFile(join(server.root, 'first.html'), 'utf8')).toContain('<article>second</article>');
  });

  it('can delete the rendered file with its source', async () => {
    await write('page.html.pm', '#lang pollen\n\npage');
    await build('page.html.pm');
    await api.move('page.html.pm', 'renamed.html.pm', false);
    expect(await readdir(server.root)).toContain('page.html');
    await build('renamed.html.pm');
    await api.delete('renamed.html.pm', true);
    expect(await readdir(server.root)).not.toContain('renamed.html');
  });

  it('leaves other files alone', async () => {
    await expect(build('missing.html.pm')).rejects.toBeInstanceOf(ApiError);
    const documents = ['notes/plain.txt', 'missing.html.pm'].map((path) => ({ path, target: null, build: true }));
    const { files, builds } = await until({ documents }, (state) => state.view.documents.length > 0 && state);
    expect([...files.keys()]).toEqual(['notes/plain.txt']);
    expect(builds.size).toBe(0);
  });

  it('notices a changed pollen.rkt', async () => {
    await mkdir(join(server.root, 'sub'));
    const code = (tag: string) => `#lang racket/base\n(provide t)\n(define (t . xs) \`(${tag} ,@xs))\n`;
    await writeFile(join(server.root, 'sub/x.html.pm'), '#lang pollen\n\n◊t{x}');
    const saved = await write('sub/pollen.rkt', code('one'));
    // Someone who has the page open hears of both
    const seen: string[][] = [];
    await until({ documents: [{ path: 'sub/x.html.pm', target: null, build: true }] }, ({ builds }) => {
      const found = builds.get('sub/x.html.pm');
      if (found?.status !== 'done' || !found.output) return false;
      seen.push(summary(traceOf('#lang pollen\n\n◊t{x}', found)));
      if (seen.length === 1) void write('sub/pollen.rkt', code('two'), saved);
      return seen.length === 2;
    });
    expect(seen).toEqual([['◊t{x} => (one "x")'], ['◊t{x} => (two "x")']]);
    expect(await (await fetch(`${server.url}/sub/x.html?built=2`)).text()).toContain('<two>x</two>');
  });
});

describe('project.sync', () => {
  it('tells of changes made here at once, and of others when it looks', async () => {
    const path = 'notes/watched.txt';
    const sync = new ProjectSync(api);
    const page = new AbortController();
    const documents = [{ path, target: null, build: false }];
    sync.look({ directories: ['notes'], documents });
    void sync.run(page.signal);
    const seen = () => sync.state.get().files.get(path)?.version;
    await expect.poll(() => sync.state.get().directories.has('notes')).toBe(true);
    expect(seen()).toBeUndefined();
    const { version } = await write(path, 'one');
    await expect.poll(seen).toBe(version);

    await writeFile(join(server.root, path), 'two'); // of the same length, and within the same second
    await write('notes/other.txt', 'x');
    await expect.poll(() => sync.state.get().directories.get('notes')?.has('other.txt')).toBe(true);
    expect(seen()).toBe(version); // nobody looked
    sync.look({ directories: [], documents });
    sync.look({ directories: ['notes'], documents });
    await expect.poll(seen).toBe((await api.read(path)).version);
    expect(seen()).not.toBe(version);

    await api.delete(path, false);
    await expect.poll(seen).toBeUndefined();
    expect(sync.state.get().directories.get('notes')?.has('watched.txt')).toBe(false);
    page.abort();
  });

  it('sends a client that comes back only what it missed', async () => {
    const ask = async (have: string | null) => {
      const controller = new AbortController();
      for await (const event of api.sync({ client: 'back', have, directories: [''], opened: [], documents: [] }, controller.signal)) {
        if (event) return event; // which breaks the connection off
      }
      throw new Error('no answer');
    };
    const first = await ask(null);
    expect(first).toMatchObject({ complete: true, server: { project: expect.any(String) as string } });
    expect(await ask(first.token)).toEqual({ token: first.token, complete: false });
    await writeFile(join(server.root, 'missed.txt'), '');
    expect(await ask(first.token)).toEqual({ token: first.token, complete: false }); // nor does it look at the disk
    await until({ directories: [''] }, ({ directories }) => directories.get('')?.has('missed.txt'));
    expect(await ask(first.token)).toEqual({ token: expect.any(String) as string, complete: false, directories: { '': { 'missed.txt': 'file' } } });
    expect((await ask('of another server')).complete).toBe(true);
  });
});

describe('tags', () => {
  it('are found by the server, with how they are used', async () => {
    const link = await until({}, ({ tags, server: state }) => state?.indexing === false && tags.get('pollen.rkt#link'));
    expect(link).toMatchObject({ name: 'link', path: 'pollen.rkt', scopes: [''] });
    const details = (await api.tags(['pollen.rkt#link', '#nothing']))['pollen.rkt#link'];
    expect(details?.definition?.params.map(({ name }) => name)).toEqual(expect.arrayContaining(['#:class']));
    expect(details?.forms[0]).toMatchObject({ arguments: ['url', '#:class', 'text'], first: [{ path: 'index.html.pm' }] });
    const [argument] = details?.arguments ?? [];
    expect(await api.values('pollen.rkt#link', argument?.name ?? '', 'example.')).toEqual([{ source: 'https://example.org', kind: 'string', uses: 1 }]);
  });

  it('are listed with every use, by file and line', async () => {
    const form = (await api.tags(['pollen.rkt#note']))['pollen.rkt#note']?.forms[0];
    expect(form).toMatchObject({ key: 'body', uses: 2 });
    const uses = await api.uses('pollen.rkt#note', { form: 'body' }, 0, 20);
    expect(uses).toEqual(['◊note{a}', '◊note{b}'].map((source) => ({ path: 'features.html.pm', line: 6, source })));
    expect(await api.uses('pollen.rkt#note', null, 0, 20)).toEqual(uses);
    expect(await api.uses('pollen.rkt#note', { argument: 'text', value: 'b' }, 0, 20)).toEqual(uses.slice(1));
    expect(await api.uses('pollen.rkt#note', null, 0, 1)).toEqual(uses.slice(0, 1));
    expect(await api.uses('pollen.rkt#note', null, 1, 1)).toEqual(uses.slice(1));
    expect(await api.uses('pollen.rkt#note', null, 2, 1)).toEqual([]);
  });

  it('are listed with every value that they were given', async () => {
    const note = (source: string) => ({ key: source, source, uses: 1, first: [{ path: 'features.html.pm', line: 6, source: `◊note{${source}}` }] });
    expect(await api.given('pollen.rkt#note', 'text', 0, 20)).toEqual([note('a'), note('b')]);
    expect(await api.given('pollen.rkt#note', 'text', 1, 20)).toEqual([note('b')]);
  });

  it('and a directory tells how its pages begin', async () => {
    const { files, names } = await api.beginnings('at');
    expect(names).toEqual(['custom.html.pm']);
    expect(files.map(({ name }) => name)).toEqual(names);
    expect(files[0]?.text).toMatch(/^#lang pollen\n/);
    expect(await api.beginnings('no such directory')).toEqual({ files: [], names: [] });
  });

  it('and files are found by name', async () => {
    expect(await api.find('index', 'file')).toEqual(['index.html.pm']); // but not index.html, which is made from it
    expect(await api.find('', 'directory')).toEqual(expect.arrayContaining(['at', 'notes']));
  });
});

describe('limits', () => {
  const workers = () => {
    const out = execFileSync('ps', ['-axo', 'ppid=,command='], { encoding: 'utf8' });
    return out.split('\n').filter((line) => line.trim().startsWith(`${String(server.process.pid)} `)).length;
  };

  it('stops a document that never ends', async () => {
    const { trace, result } = await build('endless.html.pm');
    expect(trace).toMatchObject({ status: 'failed', truncated: true });
    expect(result.error?.reason).toBe('time_limit');
    expect(trace.calls.length).toBe(2000);
    await expect.poll(workers, { timeout: 8000 }).toBeLessThanOrEqual(1); // one waits for the next document
  });

  it('stops a document that takes too much memory', async () => {
    const { result } = await build('hungry.html.pm');
    expect(result.error?.reason).toBe('crashed');
  });

  it('finishes what a client asked for, also when that is gone', async () => {
    const saved = await write('slowly.html.pm', '#lang pollen\n\n◊(begin (sleep 1) "done")');
    const documents = [{ path: 'slowly.html.pm', target: null, build: true }];
    await until({ documents }, ({ builds }) => builds.get('slowly.html.pm')?.status === 'running');
    const output = () => readFile(join(server.root, 'slowly.html'), 'utf8').catch(() => '');
    await expect.poll(output, { timeout: 8000 }).toContain('done');
    const start = performance.now();
    await until({ documents }, ({ builds }) => {
      const found = builds.get('slowly.html.pm');
      return found?.status === 'done' && found.version === saved.version;
    });
    expect(performance.now() - start).toBeLessThan(900); // so it did not run again
  });
});

describe('previewing', () => {
  it('renders text that is not saved, with an example in it', async () => {
    const before = await readdir(server.root);
    const text = '#lang pollen\n\n😀 Hi .';
    const { content, version } = await api.read('index.html.pm');
    const preview = (source: string) =>
      api.preview({ path: 'index.html.pm', baseVersion: version, edit: editBetween(content ?? '', text), example: { source, at: Array.from(text).length - 1, inline: true } });
    const { html, value, error } = await preview('◊em{there}');
    expect(error).toBeNull();
    expect(html).toContain('😀 Hi <span data-pollen-rock-example=""><em>there</em></span>.');
    expect(value && formatValue(value)).toBe('(em "there")');
    expect(await preview('◊boom{}')).toEqual({ path: 'index.html.pm', html: null, value: null, error: 'boom: went wrong' });
    // Tags of code are shown in a page that can use it
    const { path } = await api.preview({ path: 'at/pollen.rkt', baseVersion: null, edit: null, example: { source: '@em{x}', at: null, inline: false } });
    expect(path).toBe('at/custom.html.pm');
    expect((await readdir(server.root)).filter((name) => name !== 'compiled')).toEqual(before.filter((name) => name !== 'compiled'));
  });
});

describe('the server itself', () => {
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
      const client = new HttpApi(own.url);
      const control = new ServerControl(client, new ActivityLog());
      const project = new ProjectSync(client);
      const follow = () => { control.follow(project.state.get(), project.isConnected.get()); };
      project.state.subscribe(follow);
      project.isConnected.subscribe(follow);
      const page = new AbortController();
      void project.run(page.signal);
      await expect.poll(() => control.state.get().status).toBe('running');
      const { startedAt } = control.state.get();
      expect(await control.clean()).toBe(true);
      expect(await control.restart()).toBe(true);
      expect(control.state.get().startedAt).toBeGreaterThan(startedAt ?? Infinity);
      expect((await client.read('index.html.pm')).content).toContain('Hello');
      await control.render();
      await expect.poll(() => control.state.get().rendering?.status, { timeout: 60_000 }).toBe('done');
      expect(control.state.get().problems.get('fails.html.pm')).toContain('went wrong');
      page.abort();
    } finally {
      await own.stop();
    }
  });
});
