import { memo, useEffect, useId, useMemo, useState, type ReactNode } from 'react';
import type { Form, GivenValue, Param, TagDetails, Use } from '../protocol/messages';
import type { Listing, ListingState } from '../core/listing';
import type { Tag } from '../core/tags';
import { cellsOf, firstOf, isSameUse, nextOf, tableOf, titleOf, written, type Cell, type Order, type UsesTable } from '../core/uses';
import { count } from '../core/words';
import type { Workspace } from '../core/workspace';
import { Choice, Source } from './controls';
import { useStore } from './useStore';

/** How many rows there are before someone asks for more. */
const FEW = 8;
const FEW_OF_FORM = 3;

const NO_PARAMS: readonly Param[] = [];

interface Shared {
  readonly tag: Tag;
  readonly details: TagDetails;
  readonly picked: Use | null;
  readonly onPick: (use: Use) => void;
  readonly workspace: Workspace;
}

/** Every use of a tag, as rows of one table. A click on one picks it. Not made again for each letter typed above it. */
export const Uses = memo(function Uses(props: Shared) {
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
      <Rows key={key} title={title} order={order} table={table} {...props} />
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

function Rows({ title, order, table, ...shared }: Shared & { title: string; order: Order; table: UsesTable }) {
  const columns = order.by === 'value' ? [order.argument] : table.columns;
  // Without arguments that differ, there is still something to pick
  const given = (columns.length > 0 ? columns : ['Source']).map((name) => <th key={name} scope="col">{name}</th>);
  const place = [<th key="File" scope="col">File</th>, <th key="Line" scope="col" className="line">Line</th>];
  return (
    <table className="uses" aria-labelledby={title} data-by={order.by} data-columns={Math.min(given.length, 3)}>
      <thead><tr>{order.by === 'file' ? [...place, ...given] : [...given, ...place]}</tr></thead>
      {order.by === 'arguments' && shared.details.forms.map((form) => <OfForm key={form.key} form={form} table={table} {...shared} />)}
      {order.by === 'file' && <ByFile table={table} {...shared} />}
      {order.by === 'value' && <ByValue argument={order.argument} {...shared} />}
    </table>
  );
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

/** The first few of a listing, and more when asked. */
function useUnfolding<T>(listing: Listing<T>, total: number, few: number): Unfolding<T> {
  const [asked, show] = useState<number | null>(null);
  const shown = asked ?? few;
  useEffect(() => { void listing.upTo(shown); }, [listing, shown]);
  const { items, status } = useStore(listing.state);
  return { rows: items.slice(0, shown), status, total, few, shown, show, retry: () => void listing.upTo(shown) };
}

function More<T>({ of: { status, total, few, shown, show, retry }, what }: { of: Unfolding<T>; what: string }) {
  if (status === 'loading') return <p className="loading" role="status">Loading…</p>;
  if (status === 'failed') return <p>The server did not answer. <button type="button" className="link" onClick={retry}>Try again</button></p>;
  const next = nextOf(total, shown);
  if (next === null && shown <= few) return null;
  return (
    <p>
      {next !== null && (
        <button type="button" className="link" onClick={() => { show(next); }}>
          {next === total ? `Show all ${count(total, what)}` : `Show ${count(next - shown, `more ${what}`)}`}
        </button>
      )}
      {shown > few && <button type="button" className="link" onClick={() => { show(few); }}>Show fewer</button>}
    </p>
  );
}

/** File, line, and one for each argument, or for the source if there are none. */
function spanOf(columns: readonly string[]): number {
  return 2 + Math.max(1, columns.length);
}

function MoreRow({ span, children }: { span: number; children: ReactNode }) {
  return <tr className="more"><td colSpan={span}>{children}</td></tr>;
}

function OfForm({ form, table, ...shared }: Shared & { form: Form; table: UsesTable }) {
  const { tag, details, workspace } = shared;
  // After a change to the uses, the ones that we have may be wrong. The details are new then.
  const listing = useMemo(() => workspace.library.usesOf(tag.id, { form: form.key }, form.first), [workspace, tag.id, form]);
  const unfolding = useUnfolding(listing, form.uses, firstOf(form.uses, FEW_OF_FORM));
  const { index } = useStore(workspace.library.state);
  const [first] = form.first;
  const cells = first && cellsOf(first, index.setupFor(first.path).commandChar, paramsOf(details));
  return (
    <tbody>
      <tr className="group">
        <th colSpan={spanOf(table.columns)} scope="rowgroup">{titleOf(form, details, table, cells)} <span className="count">{count(form.uses, 'use')}</span></th>
      </tr>
      <UseRows uses={unfolding.rows} columns={table.columns} isByFile={false} {...shared} />
      <MoreRow span={spanOf(table.columns)}><More of={unfolding} what="use" /></MoreRow>
    </tbody>
  );
}

function ByFile({ table, ...shared }: Shared & { table: UsesTable }) {
  const { tag, details, workspace } = shared;
  // eslint-disable-next-line react-hooks/exhaustive-deps -- see OfForm
  const listing = useMemo(() => workspace.library.usesOf(tag.id, null), [workspace, tag.id, details]);
  const unfolding = useUnfolding(listing, tag.uses, firstOf(tag.uses, FEW));
  return (
    <tbody>
      <UseRows uses={unfolding.rows} columns={table.columns} isByFile {...shared} />
      <MoreRow span={spanOf(table.columns)}><More of={unfolding} what="use" /></MoreRow>
    </tbody>
  );
}

function ByValue({ argument, ...shared }: Shared & { argument: string }) {
  const { tag, details, workspace } = shared;
  // eslint-disable-next-line react-hooks/exhaustive-deps -- see OfForm
  const listing = useMemo(() => workspace.library.givenTo(tag.id, argument), [workspace, tag.id, argument, details]);
  const distinct = details.arguments.find(({ name }) => name === argument)?.distinct ?? 0;
  const unfolding = useUnfolding(listing, distinct, firstOf(distinct, FEW));
  return (
    <tbody>
      {unfolding.rows.map((value) => <ValueRow key={value.key} value={value} argument={argument} {...shared} />)}
      <MoreRow span={3}><More of={unfolding} what="value" /></MoreRow>
    </tbody>
  );
}

function paramsOf({ definition }: TagDetails): readonly Param[] {
  return definition?.params ?? NO_PARAMS;
}

/** One value, and all places where it was given. */
function ValueRow({ value, argument, tag, details, picked, onPick, workspace }: Shared & { value: GivenValue; argument: string }) {
  const { key, source, uses, first } = value;
  const listing = useMemo(() => workspace.library.usesOf(tag.id, { argument, value: key }, first), [workspace, tag.id, argument, key, first]);
  const unfolding = useUnfolding(listing, uses, first.length);
  const { index } = useStore(workspace.library.state);
  const [use] = first;
  if (!use) return null;
  const { commandChar } = index.setupFor(use.path);
  const cell = cellsOf(use, commandChar, paramsOf(details)).get(argument) ?? { kind: 'code', source };
  const places = unfolding.rows;
  const isPicked = picked !== null && places.some((place) => isSameUse(place, picked));
  return (
    <Row use={use} isPicked={isPicked} onPick={onPick}>
      <td data-name={argument}>
        <div className="given">
          <Pick use={use} isPicked={isPicked}><Given cell={cell} commandChar={commandChar} /></Pick>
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

interface Layout {
  readonly columns: readonly string[];
  /** Files are first then, and each has its name once. */
  readonly isByFile: boolean;
}

function UseRows({ uses, details, picked, workspace, columns, isByFile, onPick }: Shared & Layout & { uses: readonly Use[] }) {
  const { index } = useStore(workspace.library.state);
  return uses.map((use, i) => (
    <UseRow
      key={i} use={use} columns={columns} isByFile={isByFile} isSameFile={isByFile && uses[i - 1]?.path === use.path}
      isPicked={picked !== null && isSameUse(use, picked)} commandChar={index.setupFor(use.path).commandChar}
      params={paramsOf(details)} onPick={onPick} workspace={workspace}
    />
  ));
}

/** There can be many, and to pick one changes only two of them. */
const UseRow = memo(function UseRow({ use, columns, isByFile, isSameFile, isPicked, commandChar, params, onPick, workspace }: Layout & {
  use: Use;
  isSameFile: boolean;
  isPicked: boolean;
  commandChar: string;
  params: readonly Param[];
  onPick: (use: Use) => void;
  workspace: Workspace;
}) {
  const cells = cellsOf(use, commandChar, params);
  const given = columns.map((name, i) => {
    const cell = cells.get(name);
    const shown = cell && <Given cell={cell} commandChar={commandChar} />;
    return (
      <td key={name} data-name={name} data-given={cell !== undefined}>
        {i === 0 ? <Pick use={use} isPicked={isPicked}>{shown}</Pick> : shown}
      </td>
    );
  });
  if (given.length === 0) given.push(<td key=""><Pick use={use} isPicked={isPicked}><Source commandChar={commandChar}>{use.source}</Source></Pick></td>);
  const place = [
    <td key="File" className="file">{!isSameFile && <FileLink use={use} workspace={workspace} />}</td>,
    <td key="Line" className="line"><LineLink use={use} workspace={workspace} /></td>,
  ];
  return (
    <Row use={use} isSameFile={isSameFile} isPicked={isPicked} onPick={onPick}>
      {isByFile ? [...place, ...given] : [...given, ...place]}
    </Row>
  );
});

/** Anywhere in the row picks it, but its links go to the file. The button in it is for the keyboard. */
function Row({ use, isSameFile = false, isPicked, onPick, children }: {
  use: Use;
  isSameFile?: boolean;
  isPicked: boolean;
  onPick: (use: Use) => void;
  children: ReactNode;
}) {
  return (
    <tr
      className="use" data-picked={isPicked} data-same-file={isSameFile}
      onClick={(event) => {
        if (!(event.target instanceof Element && event.target.closest('.link'))) onPick(use);
      }}
    >
      {children}
    </tr>
  );
}

function Pick({ use, isPicked, children }: { use: Use; isPicked: boolean; children: ReactNode }) {
  return <button type="button" className="pick" aria-label={use.source} aria-pressed={isPicked}>{children}</button>;
}

/** On one line. What does not fit shows when it is picked. */
function Given({ cell, commandChar }: { cell: Cell; commandChar: string }) {
  if (cell.source.trim() === '') return <em>empty</em>;
  if (cell.kind === 'string') return <code className="pr-string">{written(cell)}</code>;
  return <Source commandChar={commandChar}>{cell.source.trim()}</Source>;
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
