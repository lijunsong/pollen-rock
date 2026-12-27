import { Store } from './store';

export interface ListingState<T> {
  readonly items: readonly T[];
  readonly status: 'loading' | 'ready' | 'failed';
  /** Whether there was nothing after these when we last asked. */
  readonly isWhole: boolean;
}

/** Something of which there can be many, and of which the server sends as many as someone wants to see. */
export class Listing<T> {
  readonly state = new Store<ListingState<T>>({ items: [], status: 'ready', isWhole: false });

  /** `next`: gets at most `take` of what comes after the first `skip`. */
  constructor(readonly next: (skip: number, take: number) => Promise<readonly T[]>) {}

  /** Gets what is missing of the first `count`. Never fails: after a failure one can try again. */
  async upTo(count: number): Promise<void> {
    const { items, status, isWhole } = this.state.get();
    const take = count - items.length;
    if (status === 'loading' || isWhole || take <= 0) return;
    this.state.update({ status: 'loading' });
    try {
      const found = await this.next(items.length, take);
      this.state.update({ items: [...items, ...found], status: 'ready', isWhole: found.length < take });
    } catch {
      this.state.update({ status: 'failed' });
    }
  }
}
