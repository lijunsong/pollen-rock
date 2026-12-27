import type { Value } from '../protocol/messages';
import { allCommands, parse } from './parser';
import { read } from './positions';
import { Store } from './store';
import type { TagIndex } from './tags';
import type { Trace } from './trace';

const ELEMENTS: ReadonlySet<string> = new Set(['title', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6']);

/**
 * Which tags were seen to make a heading when a document ran. Projects name their own
 * tags, so names tell nothing. This is remembered by tag, not by place, so that the text
 * looks the same while it is being changed and has not run again.
 */
export class Headings {
  readonly state = new Store<ReadonlyMap<string, boolean>>(new Map());

  learn(trace: Trace, path: string, index: TagIndex): void {
    const outcomes = new Map(trace.calls.map(({ span, outcome }) => [span.from, outcome]));
    const known = this.state.get();
    const seen = new Map<string, boolean>();
    for (const { from, head, body } of allCommands(parse(trace.text, index.setupFor(path).commandChar).nodes)) {
      const outcome = outcomes.get(from);
      if (!head || !body || outcome?.kind !== 'returned') continue;
      seen.set(index.idFor(read(trace.text, head), path), madeHeading(outcome.values[0]));
    }
    // Setting it anew would draw every open document again
    if ([...seen].some(([id, isHeading]) => known.get(id) !== isHeading)) this.state.set(new Map([...known, ...seen]));
  }
}

/** Whether a tag makes a heading in a file: as it was seen, or else, without a function of its own, by its name. */
export function isHeading(name: string, path: string, seen: ReadonlyMap<string, boolean>, index: TagIndex): boolean {
  const id = index.idFor(name, path);
  return seen.get(id) ?? (id === `#${name}` && ELEMENTS.has(name));
}

/** As text in Markdown pages, else as an X-expression. */
function madeHeading(value: Value | undefined): boolean {
  if (value?.kind === 'string') return ELEMENTS.has(/^\s*<(\w+)[\s>]/.exec(value.text)?.[1] ?? '');
  const [first] = value?.kind === 'list' ? value.items : [];
  return first?.kind === 'symbol' && ELEMENTS.has(first.text);
}
