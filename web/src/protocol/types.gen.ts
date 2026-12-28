// Generated from protocol/schema.json by `npm run generate`. Do not edit.

/**
 * Path relative to the project root, separated by "/", without "." or "..".
 */
export type Path = string;
/**
 * What a poly source can be rendered to: the extension of the output file, such as html or ltx.
 */
export type Target = string;
/**
 * source: Pollen makes other files from it. output: one of those. file: any other. sources: a directory with sources in it, at any depth. directory: any other.
 */
export type Role = "source" | "output" | "file" | "sources" | "directory";
/**
 * SHA-256 of the file's bytes, in lowercase hex.
 */
export type Version = string;
/**
 * What became of a document: the saved file was run once while recording its function calls, and then rendered.
 */
export type Build = RunningBuild | FinishedBuild;
/**
 * Start (inclusive) and end (exclusive), counted in Unicode code points with every line break as one. JavaScript strings count UTF-16 units, so convert before use.
 *
 * @minItems 2
 * @maxItems 2
 */
export type Range = [number, number];
/**
 * A Racket value, simplified for display.
 */
export type Value = StringValue | NumberValue | BooleanValue | SymbolValue | VoidValue | ListValue | OpaqueValue;
export type Outcome = PendingOutcome | ReturnedOutcome | RaisedOutcome;
/**
 * How many it wants at most.
 */
export type Take = number;
/**
 * Whether to also delete the file rendered from it: a.html for a.html.pm. It is kept if another source has the same output. Means nothing for directories and files that are not Pollen sources.
 */
export type DeleteOutput = boolean;
export type ErrorCode = "bad_request" | "not_found" | "conflict" | "not_text" | "not_buildable" | "internal";

/**
 * Messages between the editor and the server. Each method is POST /rpc/<method> with a JSON body matching <Method>Params, or NoParams. Methods answer with <Method>Result, or EmptyResult if there is nothing to say. Only project.sync answers with a stream: a SyncEvent per line, and an empty line now and then as a sign of life. Failed requests answer with ErrorResult and a 4xx or 5xx status.
 */
export interface Protocol {
  ProjectSyncParams: ProjectSyncParams;
  SyncEvent: SyncEvent;
  ProjectFindParams: ProjectFindParams;
  ProjectFindResult: ProjectFindResult;
  ProjectRenderParams: ProjectRenderParams;
  NoParams: NoParams;
  TagsReadParams: TagsReadParams;
  TagsReadResult: TagsReadResult;
  TagsUsesParams: TagsUsesParams;
  TagsUsesResult: TagsUsesResult;
  TagsGivenParams: TagsGivenParams;
  TagsGivenResult: TagsGivenResult;
  TagsValuesParams: TagsValuesParams;
  TagsValuesResult: TagsValuesResult;
  FileReadParams: FileReadParams;
  FileReadResult: FileReadResult;
  FileWriteParams: FileWriteParams;
  FileWriteResult: FileWriteResult;
  DirectoryBeginningsParams: DirectoryBeginningsParams;
  DirectoryBeginningsResult: DirectoryBeginningsResult;
  DirectoryCreateParams: DirectoryCreateParams;
  EntryMoveParams: EntryMoveParams;
  EntryDeleteParams: EntryDeleteParams;
  EmptyResult: EmptyResult;
  DocumentBuildParams: DocumentBuildParams;
  DocumentPreviewParams: DocumentPreviewParams;
  DocumentPreviewResult: DocumentPreviewResult;
  ErrorResult: ErrorResult;
}
/**
 * Follows the project. The answer never ends by itself, except when the same client asks again, such as to look at something else. That may be done at any time, and as often as the connection breaks.
 */
export interface ProjectSyncParams {
  /**
   * Any name that no other client has.
   */
  client: string;
  /**
   * The token of the state that the client has, or null. Then the server looks at the whole project, for what other programs changed.
   */
  have: string | null;
  /**
   * Those to list; "" is the project root.
   */
  directories: string[];
  /**
   * Those of the directories that someone has just unfolded. The server reads them again before it answers, and nothing else: it does not notice by itself what other programs change.
   */
  opened: string[];
  /**
   * The files to follow.
   */
  documents: OpenDocument[];
}
export interface OpenDocument {
  path: Path;
  /**
   * Which of its targets to render a poly source to. null for the first, and for other documents.
   */
  target: Target | null;
  /**
   * Whether to run it, now and after each change to any file of the project that the server learns of, except to those that Pollen makes. For documents whose result someone sees. Means nothing for files that are not Pollen documents.
   */
  build: boolean;
}
/**
 * What turns the last state into the next: new values, and null for what is gone. Parts without changes are left out. The first event comes at once, even if nothing has changed.
 */
export interface SyncEvent {
  /**
   * Names the state after this event.
   */
  token: string;
  /**
   * Whether to forget everything before. Then this has all of the next state.
   */
  complete: boolean;
  server?: ServerState;
  /**
   * The entries that changed, by the path of the directory and their name.
   */
  directories?: {
    [k: string]: {
      [k: string]: Role | null;
    } | null;
  };
  /**
   * By the directory of the pollen.rkt. It is for all files in it and below, up to the next one.
   */
  setups?: {
    [k: string]: Setup | null;
  };
  /**
   * By their ids, which only the server makes.
   */
  tags?: {
    [k: string]: TagSummary | null;
  };
  /**
   * Those in "documents" that exist.
   */
  files?: {
    [k: string]: FileState | null;
  };
  /**
   * Of the documents to build.
   */
  builds?: {
    [k: string]: Build | null;
  };
  /**
   * What went wrong in the pages that project.render rendered, by their paths.
   */
  problems?: {
    [k: string]: string | null;
  };
}
export interface ServerState {
  /**
   * In milliseconds since 1970. Changes when server.restart is done.
   */
  startedAt: number;
  /**
   * The name of the project's directory.
   */
  project: string;
  /**
   * Whether the server is still reading the project for the first time, so that "tags" lacks some.
   */
  indexing: boolean;
  /**
   * Another one after a change to any Racket file of the project, which can change what tags do.
   */
  code: string;
  /**
   * null if project.render was not used.
   */
  rendering: Rendering | null;
}
export interface Rendering {
  status: "running" | "done" | "stopped";
  done: number;
  total: number;
}
/**
 * Settings of a pollen.rkt, as far as they can be read without running it.
 */
export interface Setup {
  commandChar: string;
  /**
   * What poly sources are rendered to.
   */
  polyTargets: string[];
}
export interface TagSummary {
  name: string;
  /**
   * Where its function is defined. null if the project does not define one: it can come from a package, or be plain HTML, for which Pollen needs none.
   */
  path: Path | null;
  uses: number;
  /**
   * Whose files can use its function: directories in "setups". Empty for plain HTML, which all can use.
   */
  scopes: string[];
  /**
   * Of the answer of tags.read about it.
   */
  version: string;
}
export interface FileState {
  /**
   * Another one after every change, even to what it was before.
   */
  stamp: string;
  version: Version;
}
export interface RunningBuild {
  status: "running";
}
export interface FinishedBuild {
  status: "done";
  /**
   * Of the file that was run.
   */
  version: Version;
  /**
   * The character that starts a command in this document.
   */
  commandChar: string;
  /**
   * The poly-targets of a poly source, such as post.poly.pm. Empty for other documents, which have one output.
   */
  targets: Target[];
  calls: Call[];
  /**
   * Whether the recording limit was reached, so that later calls are missing.
   */
  truncated: boolean;
  /**
   * The rendered file. null if there was an error before.
   */
  output: Output | null;
  error: BuildError | null;
}
/**
 * A function call written in the document. Calls inside pollen.rkt and uses of macros are not reported.
 */
export interface Call {
  name: string;
  range: Range;
  args: Value[];
  kwargs: KeywordArg[];
  outcome: Outcome;
}
export interface StringValue {
  kind: "string";
  text: string;
  truncated: boolean;
}
export interface NumberValue {
  kind: "number";
  value: number;
}
export interface BooleanValue {
  kind: "boolean";
  value: boolean;
}
export interface SymbolValue {
  kind: "symbol";
  text: string;
}
export interface VoidValue {
  kind: "void";
}
/**
 * Includes X-expressions, which are lists starting with a symbol.
 */
export interface ListValue {
  kind: "list";
  items: Value[];
  truncated: boolean;
}
/**
 * Anything else, such as a function or struct, as Racket prints it.
 */
export interface OpaqueValue {
  kind: "opaque";
  printed: string;
}
export interface KeywordArg {
  /**
   * Without the leading "#:".
   */
  name: string;
  value: Value;
}
/**
 * It was stopped before it returned.
 */
export interface PendingOutcome {
  kind: "pending";
}
export interface ReturnedOutcome {
  kind: "returned";
  /**
   * Usually one; Racket functions may return any number.
   */
  values: Value[];
}
export interface RaisedOutcome {
  kind: "raised";
  message: string;
}
export interface Output {
  path: Path;
  /**
   * Fetch the file as /<path>?built=<version>. The browser then need not load what it has already.
   */
  version: string;
}
export interface BuildError {
  /**
   * document: the document or its pollen.rkt failed. time_limit: it ran too long. crashed: its process died, for example from using too much memory.
   */
  reason: "document" | "time_limit" | "crashed";
  message: string;
  /**
   * Where in this document, if known.
   */
  ranges: Range[];
}
export interface ProjectFindParams {
  /**
   * Words that must all be in the name. "" finds everything.
   */
  query: string;
  kind: "file" | "directory";
}
/**
 * The best matches first, and not all of many.
 */
export interface ProjectFindResult {
  paths: Path[];
}
/**
 * Renders every page that is out of date, one by one, or stops doing so. SyncEvent tells how far it is.
 */
export interface ProjectRenderParams {
  start: boolean;
}
export interface NoParams {}
export interface TagsReadParams {
  ids: string[];
}
/**
 * By id. Tags that are gone are left out.
 */
export interface TagsReadResult {
  tags: {
    [k: string]: TagDetails;
  };
}
export interface TagDetails {
  /**
   * How many files use it.
   */
  files: number;
  definition: Definition | null;
  /**
   * The most common first, and not all of many.
   */
  forms: Form[];
  /**
   * All that it can take or has taken.
   */
  arguments: GivenArgument[];
}
/**
 * What can be told of a tag function without running it.
 */
export interface Definition {
  line: number;
  /**
   * The comment right above it.
   */
  note: string | null;
  source: string;
  params: Param[];
}
export interface Param {
  kind: "keyword" | "positional" | "rest";
  /**
   * Keywords include their "#:".
   */
  name: string;
  optional: boolean;
}
/**
 * Uses that give the same named arguments and as many others, whatever their values.
 */
export interface Form {
  key: string;
  /**
   * The "name" of each GivenArgument that they give.
   */
  arguments: string[];
  uses: number;
  /**
   * An example of average length. A very long body is cut out.
   */
  source: string;
  /**
   * The first few. tags.uses has all.
   */
  first: Use[];
}
export interface Use {
  path: Path;
  /**
   * Where it starts. The version of a tag stays the same when only this changes.
   */
  line: number;
  /**
   * A very long body is cut out.
   */
  source: string;
}
export interface GivenArgument {
  name: string;
  optional: boolean;
  /**
   * How many uses give it.
   */
  uses: number;
  /**
   * How many different values it was given. One is the same as a string, as code or in braces.
   */
  distinct: number;
  /**
   * The most common first, and neither all of many nor long ones. tags.given has all.
   */
  values: UsedValue[];
}
export interface UsedValue {
  /**
   * Without quotes or braces.
   */
  source: string;
  kind: "string" | "code" | "body";
  uses: number;
}
export interface TagsUsesParams {
  id: string;
  /**
   * Null for every use.
   */
  only: OfForm | OfValue | null;
  /**
   * How many the client has already.
   */
  skip: number;
  take: Take;
}
/**
 * The uses that have a form.
 */
export interface OfForm {
  /**
   * The "key" of a Form.
   */
  form: string;
}
/**
 * The uses that gave a value to an argument.
 */
export interface OfValue {
  /**
   * The "name" of a GivenArgument.
   */
  argument: string;
  /**
   * The "key" of a GivenValue.
   */
  value: string;
}
/**
 * The next of these uses, by file and in the order of the text. Fewer than wanted if there are no more.
 */
export interface TagsUsesResult {
  uses: Use[];
}
export interface TagsGivenParams {
  id: string;
  /**
   * The "name" of a GivenArgument.
   */
  argument: string;
  /**
   * How many the client has already.
   */
  skip: number;
  take: Take;
}
/**
 * The next of all values that it was given, the most common first. Fewer than wanted if there are no more.
 */
export interface TagsGivenResult {
  values: GivenValue[];
}
export interface GivenValue {
  key: string;
  /**
   * Without quotes or braces, and only the start of a long one.
   */
  source: string;
  uses: number;
  /**
   * The first few uses that gave it. tags.uses has all.
   */
  first: Use[];
}
/**
 * For suggestions while someone types: the most common values that can be used again.
 */
export interface TagsValuesParams {
  id: string;
  argument: string;
  /**
   * What the values must contain.
   */
  typed: string;
}
export interface TagsValuesResult {
  values: UsedValue[];
}
export interface FileReadParams {
  path: Path;
  /**
   * The version that the client has, if any.
   */
  known: Version | null;
}
export interface FileReadResult {
  /**
   * null if it is still the version that the client has.
   */
  content: string | null;
  version: Version;
  /**
   * Whether this is a Pollen document, which can be built.
   */
  buildable: boolean;
}
export interface FileWriteParams {
  path: Path;
  /**
   * The version that the edit is to. null creates a new file, from nothing. If the file on disk differs, nothing is written and the error code is "conflict".
   */
  baseVersion: Version | null;
  edit: Edit;
}
/**
 * Some of a text, and what to put in its place. Counted in Unicode code points of the text as it is in the file, where "\r\n" is two.
 */
export interface Edit {
  from: number;
  to: number;
  insert: string;
}
export interface FileWriteResult {
  version: Version;
}
export interface DirectoryBeginningsParams {
  /**
   * "" for the project itself.
   */
  directory: string;
}
/**
 * How the newest markup and Markdown sources right in a directory begin, to begin another one like them. The newest first, and only some of many.
 */
export interface DirectoryBeginningsResult {
  files: Beginning[];
  /**
   * Of all such sources in it, in any order.
   */
  names: string[];
}
export interface Beginning {
  name: string;
  /**
   * Up to 1000 characters, so it can end anywhere. Line breaks are always "\n".
   */
  text: string;
}
export interface DirectoryCreateParams {
  path: Path;
}
/**
 * Renames or moves a file or directory. If something is at "to" already, nothing happens and the error code is "conflict".
 */
export interface EntryMoveParams {
  from: Path;
  to: Path;
  deleteOutput: DeleteOutput;
}
/**
 * Deletes a file, or a directory and everything in it, for good.
 */
export interface EntryDeleteParams {
  path: Path;
  deleteOutput: DeleteOutput;
}
export interface EmptyResult {}
/**
 * Forgets what became of a document, so that project.sync builds it again, in a new process.
 */
export interface DocumentBuildParams {
  path: Path;
}
/**
 * Renders a page with an example put in it, whose text need not be saved, and writes nothing.
 */
export interface DocumentPreviewParams {
  /**
   * The page to show it in. If it is not a page, the server takes one that uses the same pollen.rkt.
   */
  path: Path;
  /**
   * The version that the edit is to. If the file on disk differs, the error code is "conflict". null if the edit has the whole text.
   */
  baseVersion: Version | null;
  /**
   * Gives the text to render. null for the text on disk.
   */
  edit: Edit | null;
  example: Example;
}
export interface Example {
  /**
   * Pollen markup.
   */
  source: string;
  /**
   * Where in the text to put it, counted like Range, or null for the end.
   */
  at: number | null;
  /**
   * Whether it is part of a sentence, not a paragraph of its own.
   */
  inline: boolean;
}
export interface DocumentPreviewResult {
  /**
   * The page that it is shown in.
   */
  path: Path;
  /**
   * The page. The example is in an element with the attribute data-pollen-rock-example. null if the example failed.
   */
  html: string | null;
  /**
   * What the example evaluates to. null if it failed.
   */
  value: Value | null;
  /**
   * Why the example failed. If it did not, what is wrong with the rest of the page: the example is then on an empty one.
   */
  error: string | null;
}
export interface ErrorResult {
  error: {
    code: ErrorCode;
    message: string;
  };
}
