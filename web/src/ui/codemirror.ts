import {
  acceptCompletion, autocompletion, closeBrackets, closeBracketsKeymap, closeCompletion, selectedCompletion,
  startCompletion, type Completion, type CompletionContext, type CompletionResult,
} from '@codemirror/autocomplete';
import { defaultKeymap, history, historyKeymap, indentWithTab, isolateHistory } from '@codemirror/commands';
import { bracketMatching, HighlightStyle, syntaxHighlighting } from '@codemirror/language';
import { Annotation, Compartment, EditorSelection, EditorState, Prec, StateEffect, StateField, type Extension, type Range } from '@codemirror/state';
import {
  Decoration, drawSelection, EditorView, highlightActiveLine, keymap, lineNumbers, WidgetType, type DecorationSet,
} from '@codemirror/view';
import { tags } from '@lezer/highlight';
import { argumentsOf } from '../core/args';
import { currentTrace, type DocumentSession, type Goal } from '../core/document';
import { draftOf, firstChoice, helpAt, nextStop, wordsToWrap, type Help, type HelpContext, type Suggestion } from '../core/help';
import { isHeading } from '../core/headings';
import { racketTokens, syntaxOf, tokensOf } from '../core/highlight';
import { dialectOf, hasCommands, isProse, startOf, type Dialect } from '../core/languages';
import { allCommands, commandFrom, commandsAt, isInCode, markupOf, parse, type Command, type ParseResult } from '../core/parser';
import { applyChange, difference, paragraphAround, read, type Span } from '../core/positions';
import { isPage } from '../core/paths';
import type { FocusOn } from '../core/settings';
import { TagIndex } from '../core/tags';
import { count } from '../core/words';
import type { Workspace } from '../core/workspace';
import { languageSupport } from './languages';
import { move } from './motion';
import { drawSource } from './source';

/** Facts about the document that the editor cannot work out from its text. */
interface Context {
  readonly path: string;
  readonly dialect: Dialect;
  readonly commandChar: string;
  /** Mistakes found by running the document; dropped once the text changes. */
  readonly errors: readonly Span[];
  /** Where the command whose details are shown starts. */
  readonly selected: number | null;
  readonly index: TagIndex;
  /** By the id of a tag. */
  readonly headings: ReadonlyMap<string, boolean>;
  /** All but this around the cursor steps back. */
  readonly focusOn: FocusOn | null;
}

const setContext = StateEffect.define<Context>();

const contextField = StateField.define<Context>({
  create: () => ({
    path: '', dialect: null, commandChar: '', errors: [], selected: null, index: new TagIndex(),
    headings: new Map(), focusOn: null,
  }),
  update(value, transaction) {
    for (const effect of transaction.effects) if (effect.is(setContext)) return effect.value;
    if (!transaction.docChanged) return value;
    const selected = value.selected === null ? null : transaction.changes.mapPos(value.selected, 1);
    return { ...value, errors: [], selected };
  },
});

const NOTHING: ParseResult = { nodes: [], errors: [] };

const parseField = StateField.define<ParseResult>({
  create: () => NOTHING,
  update(value, transaction) {
    const before = transaction.startState.field(contextField);
    const { dialect, commandChar } = transaction.state.field(contextField);
    if (!transaction.docChanged && before.commandChar === commandChar && before.dialect === dialect) return value;
    return hasCommands(dialect) ? parse(transaction.newDoc.toString(), commandChar) : NOTHING;
  },
});

/** The names of tag functions where a Racket file defines them, but not of its helpers. */
const definitionsField = StateField.define<readonly Span[]>({
  create: () => [],
  update(value, transaction) {
    const { path, index } = transaction.state.field(contextField);
    const before = transaction.startState.field(contextField);
    if (!transaction.docChanged && before.path === path && before.index === index) return value;
    const names = new Set(index.tags.filter((tag) => tag.path === path).map(({ name }) => name));
    if (names.size === 0) return [];
    return [...transaction.newDoc.toString().matchAll(/^\(define\S*\s+\(?([^\s()[\]]+)/gm)].flatMap(({ index: at, 0: found, 1: name = '' }) =>
      (names.has(name) ? [{ from: at + found.length - name.length, to: at + found.length }] : []));
  },
});

const markOf = ({ from, to }: Span, name: string): Range<Decoration>[] =>
  from < to ? [Decoration.mark({ class: name }).range(from, to)] : [];

const marks = EditorView.decorations.compute([parseField, definitionsField, contextField], (state) => {
  const found: Range<Decoration>[] = [];
  const mark = (span: Span, name: string) => {
    found.push(...markOf({ from: span.from, to: Math.min(span.to, state.doc.length) }, name));
  };
  const text = state.doc.toString();
  const { errors, selected, path, dialect, index, headings } = state.field(contextField);
  const parsed = state.field(parseField);
  for (const span of syntaxOf(parsed.nodes)) mark(span, 'pr-code');
  if (hasCommands(dialect)) for (const token of tokensOf(text, parsed.nodes)) mark(token, `pr-${token.kind}`);
  else if (dialect === 'racket') for (const token of racketTokens(text)) mark(token, `pr-${token.kind}`);

  const known = new Map<string, boolean>(); // looked up once, not for each of thousands
  const makesHeading = (name: string) => {
    const makes = known.get(name) ?? isHeading(name, path, headings, index);
    known.set(name, makes);
    return makes;
  };
  const isText = isProse(path, dialect);
  for (const command of allCommands(parsed.nodes)) {
    const { head, body } = command;
    if (isText && head && body && makesHeading(read(text, head))) mark(body.content, 'pr-heading');
    const name = nameOf(state, command);
    if (name) mark(name, command.from === selected ? 'pr-open pr-chosen' : 'pr-open');
  }
  for (const name of state.field(definitionsField)) mark(name, 'pr-name pr-open');

  for (const error of [...parsed.errors, ...errors]) mark(error, 'pr-error');
  return Decoration.set(found, true);
});

/** The tag and the value that the cursor is in. Apart from the other marks, which are more work than each move is worth. */
const editing = EditorView.decorations.compute([parseField, 'selection'], (state) => {
  const { from, to } = state.selection.main;
  const command = commandsAt(state.field(parseField), from).at(-1);
  if (!command) return Decoration.none;
  const argument = argumentsOf(state.doc.toString(), command).find(({ kind, span }) =>
    kind === 'string' && span.from <= from && to <= span.to);
  const here = markupOf(command).flatMap((span) => markOf(span, 'pr-here'));
  return Decoration.set(argument ? [...here, ...markOf(argument.span, 'pr-editing')] : here, true);
});

/** The lines that stay while the others step back. */
const focus = EditorView.decorations.compute(['doc', 'selection', contextField], (state) => {
  const { focusOn } = state.field(contextField);
  if (focusOn === null) return Decoration.none;
  const { main } = state.selection;
  const { from, to } = focusOn === 'line' ? main : paragraphAround(state.doc.toString(), main);
  const lines: Range<Decoration>[] = [];
  for (let line = state.doc.lineAt(from); ; line = state.doc.line(line.number + 1)) {
    lines.push(Decoration.line({ class: 'pr-near' }).range(line.from));
    if (line.to >= to) return Decoration.set(lines);
  }
});

/** The style sheet does the rest. */
const appearance = EditorView.editorAttributes.compute([contextField], (state) => {
  const { path, dialect, focusOn } = state.field(contextField);
  return { class: `${isProse(path, dialect) ? 'prose' : ''}${focusOn === null ? '' : ' focused'}` };
});

/** The first line, which says that this is Pollen. Needed, but not worth reading. */
const languageLine = EditorView.decorations.compute(['doc'], (state) =>
  state.doc.line(1).text.startsWith('#lang ') ? Decoration.set(Decoration.line({ class: 'pr-lang' }).range(0)) : Decoration.none);

/** What to click on: ◊em, or only the ◊ of ◊(code), which can be long. Null for a command without details. */
function nameOf(state: EditorState, { from, head }: Command): Span | null {
  if (!head) return null;
  const isCode = state.sliceDoc(head.from, head.from + 1) === '(';
  return { from, to: isCode ? from + 1 : head.to };
}

/** The place in the text where React shows the details of a command. */
class CardWidget extends WidgetType {
  constructor(readonly host: HTMLElement) { super(); }
  override eq(other: CardWidget): boolean { return other.host === this.host; }
  toDOM(): HTMLElement { return this.host; }
  override ignoreEvent(): boolean { return true; }
}

const cardHost = StateField.define<HTMLElement>({
  create: () => {
    const host = document.createElement('div');
    host.className = 'card-host';
    return host;
  },
  update: (host) => host,
});

const card = EditorView.decorations.compute([contextField, parseField, cardHost], (state): DecorationSet => {
  const { selected } = state.field(contextField);
  const command = selected === null ? undefined : commandFrom(state.field(parseField), selected);
  if (!command) return Decoration.none;
  // Below the arguments. A body can be a whole chapter.
  const end = state.doc.lineAt(Math.min(command.body?.from ?? command.to, state.doc.length)).to;
  return Decoration.set(Decoration.widget({ widget: new CardWidget(state.field(cardHost)), block: true, side: 1 }).range(end));
});

/** Of the language around the commands. They share two colours, so that the commands stand out. */
const colours = HighlightStyle.define([
  { tag: [tags.keyword, tags.tagName, tags.propertyName, tags.attributeName, tags.meta], class: 'host-keyword' },
  { tag: [tags.literal, tags.attributeValue, tags.atom, tags.monospace, tags.url], class: 'host-string' },
  { tag: [tags.comment, tags.processingInstruction], class: 'host-comment' },
  { tag: tags.heading, class: 'host-heading' },
]);
const language = new Compartment();

/** What typing "(" and the like also closes. In prose, a quote or parenthesis usually stands alone. */
const bracketsToClose = (workspace: Workspace): Extension => EditorState.languageData.of((state, position) => {
  if (!workspace.settings.get().closeBrackets) return [{ closeBrackets: { brackets: [] } }];
  const { path } = state.field(contextField);
  if (!isPage(path)) return [{ closeBrackets: { brackets: ['(', '[', '{', '"'] } }];
  return [{ closeBrackets: { brackets: isInCode(state.field(parseField), position) ? ['(', '[', '{', '"'] : ['[', '{'] } }];
});

/** When a command is chosen, its details unfold below it, and the marker is drawn over its name. */
function unfold(view: EditorView): void {
  // A mask, since what is clipped cannot be clicked, and one may already be on the way to a button in it
  const mask = 'linear-gradient(#000, #000) no-repeat';
  move(view.state.field(cardHost), [{ mask, maskSize: '100% 0%' }, { mask, maskSize: '100% 100%' }]);
  const name = view.contentDOM.querySelector('.pr-chosen');
  if (name) move(name, [{ backgroundSize: '0% 100%' }, { backgroundSize: '100% 100%' }]);
}

interface Kept {
  readonly state: EditorState;
  /** Where it went last. A place to go to can be set while the text is not shown. */
  readonly goal: Goal | null;
  readonly scroll: StateEffect<unknown>;
}

/** Undo and scrolling of files that are open but not shown. */
const kept = new WeakMap<DocumentSession, Kept>();

export interface EditorHandle {
  /** Where to show the details of the selected command. */
  readonly card: HTMLElement;
  destroy(): void;
}

export function createEditor(parent: HTMLElement, session: DocumentSession, workspace: Workspace): EditorHandle {
  const before = kept.get(session);
  const { text } = session.state.get();
  const view = new EditorView({
    parent,
    state: before?.state ?? EditorState.create({
      doc: text,
      selection: { anchor: startOf(text) },
      extensions: extensionsFor(session, workspace),
    }),
    ...(before && { scrollTo: before.scroll }),
  });

  let languageKey = '';
  const followLanguage = ({ path, dialect, commandChar }: Context) => {
    const key = JSON.stringify([path, dialect, commandChar]);
    if (key === languageKey) return;
    languageKey = key;
    const apply = (support: Extension | null) => {
      if (key === languageKey) view.dispatch({ effects: language.reconfigure(support ?? []) });
    };
    const support = languageSupport(path, dialect, commandChar);
    if (support instanceof Promise) void support.then(apply, () => { apply(null); }); // still a text to edit
    else apply(support);
  };

  let goal = session.state.get().goal;
  const goToGoal = () => {
    if (!goal) return;
    const end = view.state.doc.length;
    view.dispatch({
      selection: EditorSelection.single(Math.min(goal.from, end), Math.min(goal.to, end)),
      effects: [EditorView.scrollIntoView(Math.min(goal.from, end), { y: 'center' }), ...(goal.stops ? [setStops.of(goal.stops)] : [])],
    });
    view.focus();
  };
  const followSession = () => {
    const state = session.state.get();
    const change = difference(view.state.doc.toString(), state.text);
    if (change) view.dispatch({ changes: change }); // the file was loaded again, or a detail was changed
    const dialect = dialectOf(state.path, state.text);
    const { focus, focusOn } = workspace.settings.get();
    const context: Context = {
      path: state.path,
      dialect,
      commandChar: state.commandChar,
      errors: currentTrace(state)?.error?.spans ?? [],
      selected: state.selected,
      index: workspace.library.state.get().index,
      headings: workspace.headings.state.get(),
      focusOn: isProse(state.path, dialect) && focus ? focusOn : null,
    };
    const before = view.state.field(contextField);
    if (!sameContext(before, context)) view.dispatch({ effects: setContext.of(context) });
    if (context.selected !== null && context.selected !== before.selected) unfold(view);
    followLanguage(context);
    if (state.goal !== goal) {
      goal = state.goal;
      goToGoal();
    }
  };
  followSession();
  view.focus();
  if (goal !== before?.goal) goToGoal();
  const sources = [session.state, workspace.library.state, workspace.headings.state, workspace.settings];
  const unsubscribe = sources.map((source) => source.subscribe(followSession));
  // Letters can get another size without a change to the text
  const measure = () => { view.requestMeasure(); };
  unsubscribe.push(workspace.settings.subscribe(measure));
  document.fonts.addEventListener('loadingdone', measure);
  unsubscribe.push(() => { document.fonts.removeEventListener('loadingdone', measure); });

  return {
    card: view.state.field(cardHost),
    destroy() {
      for (const stop of unsubscribe) stop();
      closeCompletion(view);
      kept.set(session, { state: view.state, goal, scroll: view.scrollSnapshot() });
      languageKey = '';
      view.destroy();
    },
  };
}

function extensionsFor(session: DocumentSession, workspace: Workspace): Extension {
  return [
    contextField,
    parseField,
    definitionsField,
    cardHost,
    exampleField,
    stopsField,
    Prec.low(editing), // around the marks, which look different in it
    marks,
    focus,
    card,
    appearance,
    languageLine,
    language.of([]),
    syntaxHighlighting(colours),
    bracketMatching(),
    bracketsToClose(workspace),
    closeBrackets(),
    keymap.of(closeBracketsKeymap),
    typeCommandChar(workspace),
    suggestions(session, workspace),
    lineNumbers(),
    history(),
    drawSelection(),
    highlightActiveLine(),
    EditorView.lineWrapping,
    EditorView.contentAttributes.of({ 'aria-label': 'Document text' }),
    openOnClick(session, workspace),
    keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
    EditorView.updateListener.of(({ docChanged, selectionSet, state }) => {
      if (docChanged || selectionSet) session.cursor = state.selection.main.head;
      if (docChanged) session.edit(state.doc.toString());
    }),
  ];
}

/** Marks a selection that we made of a value to choose. */
const isExample = Annotation.define<boolean>();

/** Whether what is selected is such a value, which typing replaces, and not something that the user selected. */
const exampleField = StateField.define<boolean>({
  create: () => false,
  update: (value, transaction) =>
    transaction.annotation(isExample) ?? (value && !transaction.docChanged && transaction.selection === undefined),
});

/**
 * Typing @ gives the command character, which few keyboards have; @@ gives @. With words
 * selected, either puts a command around them, whose name comes next.
 */
function typeCommandChar(workspace: Workspace): Extension {
  return EditorView.inputHandler.of((view, from, to, text) => {
    const { dialect, commandChar } = view.state.field(contextField);
    const isAt = text === '@' && commandChar !== '@' && workspace.settings.get().typeWithAt;
    if (!hasCommands(dialect) || !(isAt || text === commandChar)) return false;
    const { main } = view.state.selection;
    const isOwnChoice = from === main.from && to === main.to && !view.state.field(exampleField);
    const words = isOwnChoice ? wordsToWrap(view.state.doc.toString(), view.state.field(parseField), main) : null;
    if (words) {
      view.dispatch({
        changes: [{ from: words.from, insert: `${commandChar}{` }, { from: words.to, insert: '}' }],
        selection: { anchor: words.from + commandChar.length },
        annotations: isolateHistory.of('full'), // undoing it leaves the words as they were
        userEvent: 'input.type',
        scrollIntoView: true,
      });
      return true;
    }
    if (!isAt) return false;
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
}

function openOnClick(session: DocumentSession, workspace: Workspace): Extension {
  return [
    EditorView.domEventHandlers({
      // There is no click event: pressing the button moves the cursor, which redraws the line
      mouseup(event, view) {
        if (event.button !== 0 || !view.state.selection.main.empty) return false; // text was selected
        const position = view.posAtCoords({ x: event.clientX, y: event.clientY });
        if (position === null) return false;
        const names = [
          ...allCommands(view.state.field(parseField).nodes).flatMap((command) => nameOf(view.state, command) ?? []),
          ...view.state.field(definitionsField),
        ];
        const name = names.find(({ from, to }) => from <= position && position <= to);
        // The nearest position to a click after the end of a line is that end
        const end = name && view.coordsAtPos(name.to, -1);
        return end !== undefined && end !== null && (event.clientY < end.top || event.clientX <= end.right)
          && openAt(view, name?.from ?? position, session, workspace);
      },
    }),
    keymap.of([{ key: 'Mod-i', run: (view) => openAt(view, view.state.selection.main.head, session, workspace) }]),
  ];
}

/** Shows the details of what is at a position, or hides them again. */
function openAt(view: EditorView, position: number, session: DocumentSession, workspace: Workspace): boolean {
  const { path, selected, index } = view.state.field(contextField);
  const name = view.state.field(definitionsField).find(({ from, to }) => from <= position && position <= to);
  const tag = name && index.lookUp(view.state.sliceDoc(name.from, name.to), path);
  if (tag) {
    workspace.showTag(tag.id);
    return true;
  }
  const command = commandsAt(view.state.field(parseField), position).findLast(({ head }) => head !== null);
  if (!command) return false;
  session.select(command.from === selected ? null : command.from);
  return true;
}

// ---------------------------------------------------------------- suggestions

const PATIENCE = 400;

function helpContextOf(state: EditorState, { library }: Workspace): HelpContext {
  const { path, commandChar, index } = state.field(contextField);
  return {
    path, commandChar, index, details: library.state.get().details,
    valuesOf: (id, argument, typed) => library.valuesOf(id, argument, typed),
  };
}

interface Offered {
  readonly suggestion: Suggestion;
  readonly help: Help;
}

function suggestions(session: DocumentSession, workspace: Workspace): Extension {
  const offered = new WeakMap<Completion, Offered>();
  const source = async ({ state }: CompletionContext): Promise<CompletionResult | null> => {
    if (!hasCommands(state.field(contextField).dialect)) return null;
    const look = () => helpAt(state.doc.toString(), state.selection.main, helpContextOf(state, workspace));
    let answer = look();
    for (let round = 0; round < 2; round++) { // the first can tell what else to ask
      const answered = workspace.library.ask(answer.questions);
      if (answer.isComplete) break;
      // What is known already should not have to wait long for the rest
      await (answer.help ? Promise.race([answered, new Promise((resolve) => setTimeout(resolve, PATIENCE))]) : answered);
      answer = look();
    }
    const { help } = answer;
    if (!help) return null;
    const groups = [...new Set(help.suggestions.map(({ group }) => group))];
    const options = help.suggestions.map((suggestion): Completion => {
      const completion: Completion = {
        label: suggestion.label,
        section: { name: suggestion.group, rank: groups.indexOf(suggestion.group), header: () => drawHeader(suggestion.group, help) },
        apply: (view, _, from, to) => {
          workspace.draft.keepUntilBuilt();
          choose(view, workspace, suggestion, help, { from, to });
        },
      };
      offered.set(completion, { suggestion, help });
      return completion;
    });
    return { from: help.from, to: help.to, options, filter: false };
  };

  return [
    autocompletion({
      override: [source],
      icons: false,
      activateOnTypingDelay: 50,
      tooltipClass: () => 'suggestions',
      addToOptions: [{
        position: 20,
        render: (completion, state) => {
          const found = offered.get(completion);
          return found ? drawSuggestion(found.suggestion, state.field(contextField).commandChar) : null;
        },
      }],
    }),
    keymap.of([{ key: 'Tab', run: (view) => tab(view, offered), shift: (view) => goToStop(view, true) }]),
    EditorView.updateListener.of(({ state, startState }) => {
      const completion = selectedCompletion(state);
      if (completion === selectedCompletion(startState)) return;
      const found = completion && offered.get(completion);
      if (!found || found.suggestion.kind === 'keyword' || !isPage(session.path)) {
        workspace.draft.clear();
        return;
      }
      const { path, commandChar } = state.field(contextField);
      const { text, example } = draftOf(state.doc.toString(), found.help, found.suggestion, commandChar);
      workspace.draft.show({ path, text, example, page: session });
    }),
  ];
}

/** Takes the suggestion, and goes on to the next value once this one is chosen. */
function tab(view: EditorView, offered: WeakMap<Completion, Offered>): boolean {
  const completion = selectedCompletion(view.state);
  if (!completion || !acceptCompletion(view)) return goToStop(view, false);
  if (offered.get(completion)?.suggestion.kind === 'value') goToStop(view, false);
  return true;
}

function choose(view: EditorView, workspace: Workspace, { kind, insert }: Suggestion, { command }: Help, { from, to }: Span): void {
  const end = from + insert.length;
  let next: Span = { from: end, to: end };
  if (kind === 'keyword') next = { from: end - 1, to: end - 1 }; // between the quotes
  if (kind === 'use' && command) {
    // What it was given was there before its name, so it is not an example to replace
    const after = command.to + insert.length - (to - from);
    next = { from: after, to: after };
  } else if (kind === 'use') {
    const after = applyChange(view.state.doc.toString(), { from, to, insert });
    next = firstChoice(after, end, helpContextOf(view.state, workspace)) ?? next;
  }
  view.dispatch({
    changes: { from, to, insert },
    selection: EditorSelection.single(next.from, next.to),
    annotations: isExample.of(true),
    userEvent: 'input.complete',
    scrollIntoView: true,
  });
  if (kind !== 'value') startCompletion(view);
}

const setStops = StateEffect.define<readonly Span[]>();

/** Where one goes with Tab in a file that was just made. What is typed there is part of it. */
const stopsField = StateField.define<readonly Span[]>({
  create: () => [],
  update(stops, { changes, docChanged, effects }) {
    for (const effect of effects) if (effect.is(setStops)) return effect.value;
    return docChanged ? stops.map(({ from, to }) => ({ from: changes.mapPos(from, -1), to: changes.mapPos(to, 1) })) : stops;
  },
});

/** Behind what is written there, since that is no example to replace. */
function goToNextBlank(view: EditorView, backwards: boolean): boolean {
  const stops = view.state.field(stopsField);
  const { head } = view.state.selection.main;
  const now = stops.slice(0, -1).findIndex(({ from, to }) => from <= head && head <= to);
  const next = now < 0 ? undefined : stops[now + (backwards ? -1 : 1)];
  if (!next) return false;
  view.dispatch({
    selection: { anchor: next.to },
    // Where the text goes, Tab is for indenting again
    ...(next === stops.at(-1) && { effects: setStops.of([]) }),
    scrollIntoView: true,
  });
  return true;
}

function goToStop(view: EditorView, backwards: boolean): boolean {
  if (goToNextBlank(view, backwards)) return true;
  const { dialect, commandChar } = view.state.field(contextField);
  if (!hasCommands(dialect)) return false;
  const stop = nextStop(view.state.doc.toString(), view.state.selection.main.to, commandChar, backwards);
  if (!stop) return false;
  view.dispatch({ selection: EditorSelection.single(stop.from, stop.to), annotations: isExample.of(true), scrollIntoView: true });
  if (stop.from !== stop.to) startCompletion(view);
  return true;
}

function drawHeader(group: string, { about }: Help): HTMLElement {
  const header = document.createElement('div');
  header.className = 'suggestions-header';
  const name = document.createElement('strong');
  name.textContent = group;
  header.append(name);
  if (about) {
    const distinct = about.distinct === 1 ? 'the same value' : `${String(about.distinct)} different values`;
    const values = about.uses === 1 ? 'used once' : `${distinct} in ${count(about.uses, 'use')}`;
    header.append(` ${about.optional ? 'can be left out, ' : ''}${values}`);
  }
  return header;
}

function drawSuggestion({ kind, label, count: times, here }: Suggestion, commandChar: string): HTMLElement {
  const row = document.createElement('div');
  row.className = 'suggestion';
  const code = document.createElement('code');
  if (kind === 'use') drawSource(code, commandChar + label, commandChar);
  else code.textContent = label;
  if (kind === 'value') code.className = 'pr-string';
  const detail = document.createElement('span');
  detail.textContent = here ? 'in this file' : times.toLocaleString();
  row.append(code, detail);
  return row;
}

function sameContext(a: Context, b: Context): boolean {
  return (
    a.path === b.path &&
    a.dialect === b.dialect &&
    a.commandChar === b.commandChar &&
    a.selected === b.selected &&
    a.index === b.index &&
    a.headings === b.headings &&
    a.focusOn === b.focusOn &&
    (a.errors === b.errors || (a.errors.length === 0 && b.errors.length === 0))
  );
}
