import { describe, expect, it, vi } from 'vitest';
import { byPath, Listing } from './listing';

describe('a listing', () => {
  const ALL = ['a', 'b', 'c', 'd', 'e'];
  const next = (skip: number) => Promise.resolve(ALL.slice(skip, skip + 2));

  it('gets the next few each time, until there are no more', async () => {
    const listing = new Listing(next);
    expect(listing.state.get().items).toEqual([]);
    await listing.more();
    expect(listing.state.get()).toEqual({ items: ['a', 'b'], status: 'ready', isWhole: false });
    for (let round = 0; round < 3; round++) await listing.more();
    expect(listing.state.get()).toEqual({ items: ALL, status: 'ready', isWhole: true });
  });

  it('asks once, however often someone clicks', async () => {
    const ask = vi.fn(next);
    const listing = new Listing(ask);
    await Promise.all([listing.more(), listing.more()]);
    expect(ask.mock.calls).toEqual([[0]]);
    expect(listing.state.get().items).toEqual(['a', 'b']);
  });

  it('keeps what it has after a failure, and goes on from there', async () => {
    const ask = vi.fn(next);
    const listing = new Listing(ask);
    await listing.more();
    ask.mockRejectedValueOnce(new Error('lost'));
    await listing.more();
    expect(listing.state.get()).toMatchObject({ items: ['a', 'b'], status: 'failed' });
    await listing.more();
    expect(listing.state.get()).toMatchObject({ items: ['a', 'b', 'c', 'd'], status: 'ready' });
  });
});

it('puts together what is about one file', () => {
  const [one, two, three] = [{ path: 'b', line: 1 }, { path: 'a', line: 2 }, { path: 'b', line: 3 }];
  expect([...byPath([one, two, three])]).toEqual([['b', [one, three]], ['a', [two]]]);
});
