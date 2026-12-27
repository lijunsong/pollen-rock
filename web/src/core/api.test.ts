import { afterEach, describe, expect, it, vi } from 'vitest';
import { parseMessage, ProtocolError } from '../protocol/messages';
import { HttpApi, previewUrl, readLines } from './api';
import { ConnectionError } from './errors';

function streamOf(...chunks: Uint8Array[]): ReadableStream<Uint8Array> {
  return new ReadableStream({
    start(controller) {
      for (const chunk of chunks) controller.enqueue(chunk);
      controller.close();
    },
  });
}

async function collect(stream: ReadableStream<Uint8Array>): Promise<string[]> {
  const lines: string[] = [];
  for await (const line of readLines(stream)) lines.push(line);
  return lines;
}

describe('readLines', () => {
  it('does not depend on how the bytes are split', async () => {
    const bytes = new TextEncoder().encode('{"a":"◊😀"}\n\n{"b":1}\nrest');
    for (let size = 1; size <= bytes.length; size++) {
      const chunks: Uint8Array[] = [];
      for (let i = 0; i < bytes.length; i += size) chunks.push(bytes.slice(i, i + size));
      expect(await collect(streamOf(...chunks))).toEqual(['{"a":"◊😀"}', '', '{"b":1}', 'rest']);
    }
  });

  it('cancels the stream when the reader stops early', async () => {
    let cancelled = false;
    const stream = new ReadableStream<Uint8Array>({
      start: (controller) => { controller.enqueue(new TextEncoder().encode('a\nb\n')); },
      cancel: () => { cancelled = true; },
    });
    for await (const line of readLines(stream)) if (line === 'a') break;
    expect(cancelled).toBe(true);
  });
});

it('previewUrl escapes names', () => {
  expect(previewUrl('a b/100%?.html', '2f.1')).toBe('/a%20b/100%25%3F.html?built=2f.1');
});

describe('parseMessage', () => {
  it('rejects data that does not match the schema', () => {
    const event = { token: '1', complete: false, tags: { a: null }, directories: { '': { x: 'file', y: null } } };
    expect(parseMessage('SyncEvent', event)).toEqual(event);
    expect(() => parseMessage('SyncEvent', { ...event, token: '' })).toThrow(ProtocolError);
    expect(() => parseMessage('SyncEvent', { ...event, extra: true })).toThrow(ProtocolError);
    expect(() => parseMessage('SyncEvent', { ...event, directories: { '': { x: 'thing' } } })).toThrow(ProtocolError);
    expect(() => parseMessage('SyncEvent', { ...event, builds: { a: { status: 'done' } } })).toThrow(ProtocolError);
  });
});

describe('a lossy connection', () => {
  afterEach(() => { vi.unstubAllGlobals(); });
  const answer = (body: unknown) => new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } });

  it('is asked again for what changes nothing', async () => {
    const fetch = vi.fn().mockRejectedValueOnce(new TypeError('fetch failed')).mockResolvedValueOnce(answer({ paths: ['a'] }));
    vi.stubGlobal('fetch', fetch);
    expect(await new HttpApi().find('a', 'file')).toEqual(['a']);
    expect(fetch).toHaveBeenCalledTimes(2);
  });

  it('is not asked again for what may have been done', async () => {
    const fetch = vi.fn().mockRejectedValue(new TypeError('fetch failed'));
    vi.stubGlobal('fetch', fetch);
    await expect(new HttpApi().delete('a', true)).rejects.toThrow(ConnectionError);
    expect(fetch).toHaveBeenCalledTimes(1);
  });
});
