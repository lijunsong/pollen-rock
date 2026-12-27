import { memo, useEffect, useId, useMemo, useState, type ReactNode } from 'react';
import type { GivenValue, TagDetails, TagsUsesParams, Use } from '../protocol/messages';
import type { Listing, ListingState } from '../core/listing';
import type { Tag } from '../core/tags';
import {
  cellsOf, extentOf, firstOf, isSameUse, tableOf, titleOf, written, type Cell, type Cells, type Order, type UsesTable,
} from '../core/uses';
import { count } from '../core/words';
import type { Workspace } from '../core/workspace';
import { Choice, Source } from './controls';
import { useStore } from './useStore';

/** How many rows there are before someone asks for more. */
const FEW = 8;
const FEW_OF_FORM = 3;

interface Shared {
  readonly tag: Tag;
  readonly details: TagDetails;
  readonly table: UsesTable;
  readonly picked: Use | null;
  readonly onPick: (use: Use) => void;
  /** Tells the first of all, when it is there. */
  readonly onFirst: (use: Use) => void;
  readonly workspace: Workspace;
}

/** Every use of a tag, as rows of one table. A click on one picks it. Not made again for each letter typed above it. */
export const Uses = memo(function Uses(props: Omit<Shared, 'table'>) {
  const { tag, details } = props;
  const table = useMemo(() => tableOf(details, tag.uses), [details, tag.uses]);
  const [chosen, setChosen] = useState<string | null>(null);
  const title = useId();
  const order = table.orders.find((one) => keyOf(one) === chosen) ?? table.orders[0];
  if (!order) return null;
  const key = keyOf(order);
  return (
    <>
      <div className="uses-head">
        <h2 id={title}>{count(tag.uses, 'use')} in {count(details.files, 'file')}</h2>
        {table.orders.length > 1 && (
          <div>
            <span aria-hidden="true">List them by</span>
            <Choice label="List them by" options={table.orders.map((one) => ({ value: keyOf(one), title: nameOf(one) }))} value={key} onChange={setChosen} />
          </div>
        )}
      </div>
      {table.constants.map(({ name, source }) => <p key={name}>Every use has <code>{name} {source}</code>.</p>)}
      {/* After a change to the uses, the ones that we have may be wrong */}
      <Rows key={`${tag.version} ${key}`} title={title} order={order} {...props} table={table} />
    </>
  );
});

function keyOf(order: Order): string {
  return order.by === 'value' ? `value ${order.argument}` : order.by;
}

function nameOf(order: Order): string {
  switch (order.by) {
    case 'arguments': return 'arguments given';
    case 'file': return 'file';
    case 'value': return order.argument;
    default: return order satisfies never;
  }
}

function Rows({ title, order, ...shared }: Shared & { title: string; order: Order }) {
  const { tag, details, table } = shared;
  // Without arguments that differ, there is still something to pick
  const columns = order.by === 'value' ? [order.argument] : table.columns.length > 0 ? table.columns : [SOURCE];
  const given = columns.map((name) => <th key={name} scope="col">{name}</th>);
  const place = [<th key="File" scope="col">File</th>, <th key="Line" scope="col" className="line">Line</th>];
  return (
    <table className="uses" aria-labelledby={title} data-by={order.by} data-columns={Math.min(columns.length, 3)}>
      <thead><tr>{order.by === 'file' ? [...place, ...given] : [...given, ...place]}</tr></thead>
      {order.by === 'arguments' && details.forms.map((form, i) => (
        <OfForm key={form.key} form={form} isFirst={i === 0} columns={columns} {...shared} />
      ))}
      {order.by === 'file' && <ByFile total={tag.uses} columns={columns} {...shared} />}
      {order.by === 'value' && <ByValue argument={order.argument} {...shared} />}
    </table>
  );
}

/** Stands for the name of an argument, where there is none. */
const SOURCE = 'Source';

function useUses({ tag, workspace }: Shared, only: TagsUsesParams['only'], total: number, few: number) {
  const [listing] = useState(() => workspace.library.usesOf(tag.id, only));
  return useUnfolding(listing, total, few);
}

interface Unfolding<T> {
  readonly rows: readonly T[];
  readonly status: ListingState<T>['status'];
  readonly total: number;
  readonly few: number;
  readonly shown: number;
  readonly show: (count: number) => void;
  readonly retry: () => void;
}

/** The first few of a listing, and more when asked. `known`: what is there without asking the server. */
function useUnfolding<T>(listing: Listing<T>, total: number, few: number, known: readonly T[] = []): Unfolding<T> {
  const [shown, show] = useState(few);
  const isKnown = shown <= known.length;
  useEffect(() => { if (!isKnown) void listing.upTo(shown); }, [listing, shown, isKnown]);
  const { items, status } = useStore(listing.state);
  return {
    rows: (items.length > 0 ? items : known).slice(0, shown), status, total, few, shown, show,
    retry: () => void listing.upTo(shown),
  };
}

function useFirst(use: Use | undefined, onFirst: (use: Use) => void): void {
  useEffect(() => { if (use) onFirst(use); }, [use, onFirst]);
}

function More<T>({ of: { status, total, few, shown, show, retry }, what }: { of: Unfolding<T>; what: string }) {
  if (status === 'loading') return <p className="loading" role="status">Loading…</p>;
  if (status === 'failed') return <p>The server did not answer. <button type="button" className="link" onClick={retry}>Try again</button></p>;
  const { next } = extentOf(total, shown);
  if (!next && shown <= few) return null;
  return (
    <p>
      {next && (
        <button type="button" className="link" onClick={() => { show(next.shown); }}>
          {next.isAll ? `Show all ${count(total, what)}` : `Show ${count(next.shown - shown, `more ${what}`)}`}
        </button>
      )}
      {shown > few && <button type="button" className="link" onClick={() => { show(few); }}>Show fewer</button>}
    </p>
  );
}

function MoreRow({ children, span }: { children: ReactNode; span: number }) {
  return <tr className="more"><td colSpan={span}>{children}</td></tr>;
}

function OfForm({ form, isFirst, columns, ...shared }: Shared & {
  form: TagDetails['forms'][number];
  isFirst: boolean;
  columns: readonly string[];
}) {
  const unfolding = useUses(shared, { form: form.key }, form.uses, firstOf(form.uses, FEW_OF_FORM));
  const cells = useCells(shared);
  const { details, table, onFirst } = shared;
  const [first] = unfolding.rows;
  useFirst(isFirst ? first : undefined, onFirst);
  const span = columns.length + 2;
  return (
    <tbody>
      <tr className="group">
        <th colSpan={span} scope="rowgroup">
          {titleOf(form, details, table, first && cells(first))} <span className="count">{count(form.uses, 'use')}</span>
        </th>
      </tr>
      {unfolding.rows.map((use, i) => (
        <Row key={i} uses={[use]} {...shared}>
          <GivenCells use={use} cells={cells(use)} columns={columns} {...shared} />
          <Place use={use} {...shared} />
        </Row>
      ))}
      <MoreRow span={span}><More of={unfolding} what="use" /></MoreRow>
    </tbody>
  );
}

function ByFile({ total, columns, ...shared }: Shared & { total: number; columns: readonly string[] }) {
  const unfolding = useUses(shared, null, total, firstOf(total, FEW));
  const cells = useCells(shared);
  useFirst(unfolding.rows[0], shared.onFirst);
  return (
    <tbody>
      {unfolding.rows.map((use, i) => {
        const isSameFile = unfolding.rows[i - 1]?.path === use.path;
        return (
          <Row key={i} uses={[use]} isSameFile={isSameFile} {...shared}>
            <Place use={use} isSameFile={isSameFile} {...shared} />
            <GivenCells use={use} cells={cells(use)} columns={columns} {...shared} />
          </Row>
        );
      })}
      <MoreRow span={columns.length + 2}><More of={unfolding} what="use" /></MoreRow>
    </tbody>
  );
}

function ByValue({ argument, ...shared }: Shared & { argument: string }) {
  const { tag, details, workspace, onFirst } = shared;
  const [listing] = useState(() => workspace.library.givenTo(tag.id, argument));
  const distinct = details.arguments.find(({ name }) => name === argument)?.distinct ?? 0;
  const unfolding = useUnfolding(listing, distinct, firstOf(distinct, FEW));
  useFirst(unfolding.rows[0]?.first[0], onFirst);
  return (
    <tbody>
      {unfolding.rows.map((value, i) => <ValueRow key={i} value={value} argument={argument} {...shared} />)}
      <MoreRow span={3}><More of={unfolding} what="value" /></MoreRow>
    </tbody>
  );
}

/** One value, and all places where it was given. */
function ValueRow({ value: { source, uses, first }, argument, ...shared }: Shared & { value: GivenValue; argument: string }) {
  const { tag, workspace } = shared;
  const [listing] = useState(() => workspace.library.usesOf(tag.id, { argument, source }));
  const unfolding = useUnfolding(listing, uses, first.length, first);
  const cells = useCells(shared);
  const [use] = first;
  if (!use) return null;
  const cell = cells(use).get(argument) ?? { kind: 'code', source };
  const places = unfolding.rows;
  return (
    <Row uses={places} {...shared}>
      <td data-name={argument}>
        <div className="given">
          <Pick use={use} {...shared}><Given cell={cell} path={use.path} workspace={workspace} /></Pick>
          {uses > 1 && <span className="count">×{uses.toLocaleString()}</span>}
        </div>
      </td>
      <td className="file">
        {places.map((place, i) => <div key={i}>{places[i - 1]?.path === place.path ? ' ' : <FileLink use={place} workspace={workspace} />}</div>)}
        <More of={unfolding} what="use" />
      </td>
      <td className="line">{places.map((place, i) => <div key={i}><LineLink use={place} workspace={workspace} /></div>)}</td>
    </Row>
  );
}

/** Anywhere in the row picks it, but its links go to the file. The button in it is for the keyboard. */
function Row({ uses, isSameFile = false, picked, onPick, children }: Pick<Shared, 'picked' | 'onPick'> & {
  uses: readonly Use[];
  isSameFile?: boolean;
  children: ReactNode;
}) {
  const [first] = uses;
  const isPicked = picked !== null && uses.some((use) => isSameUse(use, picked));
  return (
    <tr
      className="use" data-picked={isPicked} data-same-file={isSameFile}
      onClick={(event) => {
        if (first && !(event.target instanceof Element && event.target.closest('.link'))) onPick(first);
      }}
    >
      {children}
    </tr>
  );
}

function Pick({ use, picked, children }: Pick<Shared, 'picked'> & { use: Use; children: ReactNode }) {
  return (
    <button type="button" className="pick" aria-label={use.source} aria-pressed={picked !== null && isSameUse(use, picked)}>{children}</button>
  );
}

function useCells({ details, workspace }: Shared): (use: Use) => Cells {
  const { index } = useStore(workspace.library.state);
  return (use) => cellsOf(use, index.setupFor(use.path).commandChar, details.definition?.params ?? []);
}

function GivenCells({ use, cells, columns, picked, workspace }: Pick<Shared, 'picked' | 'workspace'> & {
  use: Use;
  cells: Cells;
  columns: readonly string[];
}) {
  return columns.map((name, i) => {
    const cell = name === SOURCE ? { kind: 'code' as const, source: use.source } : cells.get(name);
    const shown = cell && <Given cell={cell} path={use.path} workspace={workspace} />;
    return (
      <td key={name} data-name={name} data-given={cell !== undefined}>
        {i === 0 ? <Pick use={use} picked={picked}>{shown}</Pick> : shown}
      </td>
    );
  });
}

/** On one line. What does not fit shows when it is picked. */
function Given({ cell, path, workspace }: { cell: Cell; path: string; workspace: Workspace }) {
  const { index } = useStore(workspace.library.state);
  if (cell.source.trim() === '') return <em>empty</em>;
  if (cell.kind === 'string') return <code className="pr-string">{written(cell)}</code>;
  return <Source commandChar={index.setupFor(path).commandChar}>{cell.source.trim()}</Source>;
}

function Place({ use, isSameFile = false, workspace }: Pick<Shared, 'workspace'> & { use: Use; isSameFile?: boolean }) {
  return (
    <>
      <td className="file">{!isSameFile && <FileLink use={use} workspace={workspace} />}</td>
      <td className="line"><LineLink use={use} workspace={workspace} /></td>
    </>
  );
}

function FileLink({ use, workspace }: { use: Use; workspace: Workspace }) {
  return <button type="button" className="link" title={use.path} onClick={() => { goTo(use, workspace); }}>{use.path}</button>;
}

function LineLink({ use, workspace }: { use: Use; workspace: Workspace }) {
  const line = use.line.toLocaleString();
  return <button type="button" className="link" aria-label={`${use.path}, line ${line}`} onClick={() => { goTo(use, workspace); }}>{line}</button>;
}

function goTo({ path, line, source }: Use, workspace: Workspace): void {
  void workspace.open(path, { line, words: source });
}
