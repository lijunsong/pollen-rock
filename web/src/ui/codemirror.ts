import { defaultKeymap, history, historyKeymap, indentWithTab } from '@codemirror/commands';
import { StateEffect, StateField, type EditorState, type Extension, type Range } from '@codemirror/state';
import {
  Decoration, drawSelection, EditorView, highlightActiveLine, keymap, lineNumbers, type DecorationSet,
} from '@codemirror/view';
import { currentTrace, type DocumentSession, type DocumentState } from '../core/document';
import { commandsAt, parse, type Command, type Node, type ParseResult } from '../core/parser';
import type { Span } from '../core/positions';

/** Facts about the document that the editor cannot work out from its text. */
interface Context {
  readonly buildable: boolean;
  readonly commandChar: string;
  /** Mistakes found by running the document; dropped once the text changes. */
  readonly errors: readonly Span[];
}

const setContext = StateEffect.define<Context>();

const contextField = StateField.define<Context>({
  create: () => ({ buildable: false, commandChar: '', errors: [] }),
  update(value, transaction) {
    for (const effect of transaction.effects) if (effect.is(setContext)) return effect.value;
    return transaction.docChanged && value.errors.length > 0 ? { ...value, errors: [] } : value;
  },
});

const NOTHING: ParseResult = { nodes: [], errors: [] };

const parseField = StateField.define<ParseResult>({
  create: () => NOTHING,
  update(value, transaction) {
    const before = transaction.startState.field(contextField);
    const after = transaction.state.field(contextField);
    const sameRules = before.commandChar === after.commandChar && before.buildable === after.buildable;
    if (!transaction.docChanged && sameRules) return value;
    return after.buildable ? parse(transaction.newDoc.toString(), after.commandChar) : NOTHING;
  },
});

const highlighting = EditorView.decorations.compute([parseField, contextField, 'selection'], (state) =>
  decorate(state),
);

function decorate(state: EditorState): DecorationSet {
  const marks: Range<Decoration>[] = [];
  const mark = (span: Span, name: string) => {
    const to = Math.min(span.to, state.doc.length);
    if (span.from < to) marks.push(Decoration.mark({ class: name }).range(span.from, to));
  };
  const visit = (nodes: readonly Node[]) => {
    for (const node of nodes) {
      if (node.kind === 'comment') {
        mark(node, 'pr-comment');
        continue;
      }
      mark({ from: node.from, to: node.head?.to ?? node.from + 1 }, 'pr-command');
      visit(node.children);
    }
  };
  const { nodes, errors } = state.field(parseField);
  visit(nodes);
  const active = commandsAt({ nodes, errors }, state.selection.main.head).at(-1);
  if (active) mark(active, 'pr-active');
  for (const error of [...errors, ...state.field(contextField).errors]) mark(error, 'pr-error');

  return Decoration.set(marks, true);
}

/** Typing @ gives the command character, which few keyboards have; @@ gives @. */
const typeCommandChar = EditorView.inputHandler.of((view, from, to, text) => {
  const { buildable, commandChar } = view.state.field(contextField);
  if (text !== '@' || !buildable || commandChar === '@') return false;
  const before = view.state.sliceDoc(from - commandChar.length, from);
  const change =
    from === to && before === commandChar
      ? { from: from - commandChar.length, to, insert: '@' }
      : { from, to, insert: commandChar };
  view.dispatch({
    changes: change,
    selection: { anchor: change.from + change.insert.length },
    userEvent: 'input.type',
    scrollIntoView: true,
  });
  return true;
});

const extensions: Extension = [
  contextField,
  parseField,
  highlighting,
  typeCommandChar,
  lineNumbers(),
  history(),
  drawSelection(),
  highlightActiveLine(),
  EditorView.lineWrapping,
  EditorView.contentAttributes.of({ 'aria-label': 'Document text' }),
  keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
];

export function createEditor(
  parent: HTMLElement,
  session: DocumentSession,
  onCommandsAtCursor: (commands: readonly Command[]) => void,
): { destroy: () => void } {
  const report = (state: EditorState) => {
    onCommandsAtCursor(commandsAt(state.field(parseField), state.selection.main.head));
  };
  const { text } = session.state.get();
  const view = new EditorView({
    parent,
    doc: text,
    // After the #lang line: typing before it would break the document
    selection: { anchor: /^#lang .*\n+/.exec(text)?.[0].length ?? 0 },
    extensions: [
      extensions,
      EditorView.updateListener.of((update) => {
        if (update.docChanged) session.edit(update.state.doc.toString());
        const reparsed = update.startState.field(parseField) !== update.state.field(parseField);
        if (update.selectionSet || reparsed) report(update.state);
      }),
    ],
  });

  const followSession = () => {
    const { text } = session.state.get();
    const shown = view.state.doc.toString();
    if (text !== shown) view.dispatch({ changes: difference(shown, text) }); // the file was loaded again
    const context = contextOf(session.state.get());
    if (sameContext(view.state.field(contextField), context)) return;
    view.dispatch({ effects: setContext.of(context) });
  };
  followSession();
  report(view.state);
  view.focus();
  const unsubscribe = session.state.subscribe(followSession);

  return {
    destroy() {
      unsubscribe();
      view.destroy();
    },
  };
}

/** The one change that turns `before` into `after`, so that the cursor and undo survive. */
function difference(before: string, after: string): { from: number; to: number; insert: string } {
  const shorter = Math.min(before.length, after.length);
  let start = 0;
  while (start < shorter && before[start] === after[start]) start++;
  let end = 0;
  while (end < shorter - start && before.at(-1 - end) === after.at(-1 - end)) end++;
  return { from: start, to: before.length - end, insert: after.slice(start, after.length - end) };
}

function contextOf(state: DocumentState): Context {
  const { buildable, commandChar } = state;
  return { buildable, commandChar, errors: currentTrace(state)?.error?.spans ?? [] };
}

function sameContext(a: Context, b: Context): boolean {
  return (
    a.buildable === b.buildable &&
    a.commandChar === b.commandChar &&
    (a.errors === b.errors || (a.errors.length === 0 && b.errors.length === 0))
  );
}
