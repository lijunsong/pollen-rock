import { Store } from './store';

export interface ListingState<T> {
  readonly items: readonly T[];
  readonly status: 'loading' | 'ready' | 'failed';
}

/** The most that the server sends at once: Take in protocol/schema.json. */
export const MOST_AT_ONCE = 100;

/** Something of which there can be many, and of which the server sends as many as someone wants to see. */
export class Listing<T> {
  readonly state: Store<ListingState<T>>;
  /** Whether there was nothing after these when we last asked. */
  #isWhole = false;

  /** `next`: gets at most `take` of what comes after the first `skip`. `known`: the first few, if we have them. */
  constructor(readonly next: (skip: number, take: number) => Promise<readonly T[]>, known: readonly T[] = []) {
    this.state = new Store<ListingState<T>>({ items: known, status: 'ready' });
  }

  /** Gets what is missing of the first `count`. Never fails: after a failure one can try again. */
  async upTo(count: number): Promise<void> {
    const isEnough = () => this.#isWhole || this.state.get().items.length >= count;
    if (this.state.get().status === 'loading' || isEnough()) return;
    this.state.update({ status: 'loading' });
    try {
      while (!isEnough()) {
        const { items } = this.state.get();
        const take = Math.min(MOST_AT_ONCE, count - items.length);
        const found = await this.next(items.length, take);
        this.#isWhole = found.length < take;
        this.state.update({ items: [...items, ...found] });
      }
      this.state.update({ status: 'ready' });
    } catch {
      this.state.update({ status: 'failed' });
    }
  }
}
