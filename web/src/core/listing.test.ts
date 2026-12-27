import { describe, expect, it, vi } from 'vitest';
import { Listing, MOST_AT_ONCE } from './listing';

describe('a listing', () => {
  const ALL = ['a', 'b', 'c', 'd', 'e'];
  const next = (skip: number, take: number) => Promise.resolve(ALL.slice(skip, skip + take));

  it('gets what is missing, until there are no more', async () => {
    const ask = vi.fn(next);
    const listing = new Listing(ask);
    expect(listing.state.get().items).toEqual([]);
    await listing.upTo(2);
    expect(listing.state.get()).toEqual({ items: ['a', 'b'], status: 'ready' });
    await listing.upTo(1);
    for (let round = 0; round < 2; round++) await listing.upTo(9);
    expect(listing.state.get()).toEqual({ items: ALL, status: 'ready' });
    expect(ask.mock.calls).toEqual([[0, 2], [2, 7]]);
  });

  it('begins with what is known, and never asks for more at once than the server sends', async () => {
    const many = Array.from({ length: 300 }, (_, i) => String(i));
    const ask = vi.fn((skip: number, take: number) => Promise.resolve(many.slice(skip, skip + take)));
    const listing = new Listing(ask, many.slice(0, 3));
    await listing.upTo(3);
    expect(ask).not.toHaveBeenCalled();
    await listing.upTo(203);
    expect(listing.state.get().items).toEqual(many.slice(0, 203));
    expect(ask.mock.calls).toEqual([[3, MOST_AT_ONCE], [103, MOST_AT_ONCE]]);
  });

  it('asks once, however often someone clicks', async () => {
    const ask = vi.fn(next);
    const listing = new Listing(ask);
    await Promise.all([listing.upTo(2), listing.upTo(2)]);
    expect(ask).toHaveBeenCalledTimes(1);
    expect(listing.state.get().items).toEqual(['a', 'b']);
  });

  it('keeps what it has after a failure, and goes on from there', async () => {
    const ask = vi.fn(next);
    const listing = new Listing(ask);
    await listing.upTo(2);
    ask.mockRejectedValueOnce(new Error('lost'));
    await listing.upTo(4);
    expect(listing.state.get()).toMatchObject({ items: ['a', 'b'], status: 'failed' });
    await listing.upTo(4);
    expect(listing.state.get()).toMatchObject({ items: ['a', 'b', 'c', 'd'], status: 'ready' });
  });
});
