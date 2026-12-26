import { describe, expect, it } from 'vitest';
import { parseMessage, ProtocolError } from '../protocol/messages';
import { previewUrl, readLines } from './api';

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
  expect(previewUrl('a b/100%?.html', 2)).toBe('/a%20b/100%25%3F.html?built=2');
});

describe('parseMessage', () => {
  it('rejects data that does not match the schema', () => {
    expect(() => parseMessage('BuildEvent', { type: 'done', seq: 0 })).toThrow(ProtocolError);
    expect(() => parseMessage('BuildEvent', { type: 'done', seq: 1, extra: true })).toThrow(ProtocolError);
    expect(parseMessage('BuildEvent', { type: 'done', seq: 1 })).toEqual({ type: 'done', seq: 1 });
  });
});
