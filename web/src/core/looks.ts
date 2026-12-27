import type { Value } from '../protocol/messages';
import { elementIn } from './match';
import { allCommands, parse } from './parser';
import { Store } from './store';
import type { TagIndex } from './tags';
import type { Outcome, Trace } from './trace';

/** How the text of a tag is drawn while writing: as what it becomes on the page. */
export type Look = 'title' | 'h1' | 'h2' | 'h3' | 'h4' | 'emphasis' | 'strong' | 'code' | 'link';

const ELEMENTS: ReadonlyMap<string, Look> = new Map([
  ['title', 'title'],
  ['h1', 'h1'], ['h2', 'h2'], ['h3', 'h3'], ['h4', 'h4'], ['h5', 'h4'], ['h6', 'h4'],
  ['em', 'emphasis'], ['i', 'emphasis'], ['cite', 'emphasis'], ['dfn', 'emphasis'],
  ['strong', 'strong'], ['b', 'strong'],
  ['code', 'code'], ['kbd', 'code'], ['samp', 'code'], ['tt', 'code'], ['pre', 'code'],
  ['a', 'link'],
]);

/**
 * What each tag was seen to make when a document ran. Projects name their own tags,
 * so names tell nothing. This is remembered by tag, not by place, so that the text
 * keeps its looks while it is being changed and has not run again.
 */
export class Looks {
  readonly state = new Store<ReadonlyMap<string, Look | null>>(new Map());

  learn(trace: Trace, path: string, index: TagIndex): void {
    const outcomes = new Map(trace.calls.map(({ span, outcome }) => [span.from, outcome]));
    const known = this.state.get();
    const seen = new Map<string, Look | null>();
    for (const { from, head, body } of allCommands(parse(trace.text, index.setupFor(path).commandChar).nodes)) {
      const outcome = outcomes.get(from);
      if (!head || !body || outcome?.kind !== 'returned') continue;
      seen.set(index.idFor(trace.text.slice(head.from, head.to), path), lookOf(outcome));
    }
    // Setting it anew would draw every open document again
    if ([...seen].some(([id, look]) => known.get(id) !== look)) this.state.set(new Map([...known, ...seen]));
  }
}

/** What a tag looks like in a file: as it was seen, or else, without a function of its own, by its name. */
export function lookFor(name: string, path: string, looks: ReadonlyMap<string, Look | null>, index: TagIndex): Look | null {
  const seen = looks.get(index.idFor(name, path));
  if (seen !== undefined) return seen;
  return index.isDefined(name, path) ? null : ELEMENTS.get(name) ?? null;
}

function lookOf(outcome: Extract<Outcome, { kind: 'returned' }>): Look | null {
  const [value] = outcome.values;
  const element = value && elementOf(value);
  return (element !== undefined && ELEMENTS.get(element)) || null;
}

function elementOf(value: Value): string | undefined {
  // As in Markdown pages. Of a long one, the closing tag was cut off.
  if (value.kind === 'string') return elementIn(value.text)?.tag ?? /^\s*<([a-z][a-z0-9]*)[\s>]/.exec(value.text)?.[1];
  const [first] = value.kind === 'list' ? value.items : [];
  return first?.kind === 'symbol' ? first.text : undefined;
}
