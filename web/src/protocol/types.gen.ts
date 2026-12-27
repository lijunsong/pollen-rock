// Generated from protocol/schema.json by `npm run generate`. Do not edit.

/**
 * project.watch reports changes to files until the client leaves. It never ends by itself.
 */
export type WatchEvent = ReadyEvent | ChangedEvent;
/**
 * 1, 2, 3, ... within one stream.
 */
export type Seq = number;
/**
 * Path relative to the project root, separated by "/", without "." or "..".
 */
export type Path = string;
/**
 * project.render renders every page that is out of date, one by one. The last event is always "done". To stop, close the connection.
 */
export type RenderEvent = TotalEvent | RenderedEvent | DoneEvent;
/**
 * SHA-256 of the file's bytes, in lowercase hex.
 */
export type Version = string;
/**
 * Whether to also delete the file rendered from it: a.html for a.html.pm. It is kept if another source has the same output. Means nothing for directories and files that are not Pollen sources.
 */
export type DeleteOutput = boolean;
/**
 * What a poly source can be rendered to: the extension of the output file, such as html or ltx.
 */
export type Target = string;
/**
 * document.build runs the saved file once while recording its function calls, then renders it. The last event is always exactly one of "done" or "error".
 */
export type BuildEvent =
  | StartedEvent
  | ConfigEvent
  | CallEvent
  | ReturnEvent
  | RaisedEvent
  | TruncatedEvent
  | PreviewEvent
  | DoneEvent
  | BuildErrorEvent;
/**
 * Identifies one call within one build.
 */
export type CallId = number;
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
export type ErrorCode = "bad_request" | "not_found" | "conflict" | "not_text" | "not_buildable" | "internal";

/**
 * Messages between the editor and the server. Each method is POST /rpc/<method> with a JSON body matching <Method>Params, or NoParams. Plain methods answer with <Method>Result, or EmptyResult if there is nothing to say. Streaming methods answer with one JSON object per line; blank lines are heartbeats. Failed requests answer with ErrorResult and a 4xx or 5xx status. See DESIGN.md.
 */
export interface Protocol {
  ProjectListParams: ProjectListParams;
  ProjectListResult: ProjectListResult;
  WatchEvent: WatchEvent;
  ProjectSourcesResult: ProjectSourcesResult;
  RenderEvent: RenderEvent;
  ServerStatusResult: ServerStatusResult;
  NoParams: NoParams;
  FileReadParams: FileReadParams;
  FileReadResult: FileReadResult;
  FileWriteParams: FileWriteParams;
  FileWriteResult: FileWriteResult;
  DirectoryCreateParams: DirectoryCreateParams;
  EntryMoveParams: EntryMoveParams;
  EntryDeleteParams: EntryDeleteParams;
  EmptyResult: EmptyResult;
  DocumentBuildParams: DocumentBuildParams;
  BuildEvent: BuildEvent;
  DocumentPreviewParams: DocumentPreviewParams;
  DocumentPreviewResult: DocumentPreviewResult;
  ErrorResult: ErrorResult;
}
export interface ProjectListParams {
  /**
   * Directory to list; "" is the project root.
   */
  path: string;
}
export interface ProjectListResult {
  entries: Entry[];
}
export interface Entry {
  name: string;
  kind: "file" | "directory";
}
/**
 * Changes from now on will be reported. Comes first; the client should catch up with what it missed before.
 */
export interface ReadyEvent {
  seq: Seq;
  type: "ready";
}
/**
 * Includes changes the client itself asked for. Hidden files, compiled and node_modules are left out.
 */
export interface ChangedEvent {
  seq: Seq;
  type: "changed";
  added: Path[];
  removed: Path[];
  modified: Path[];
}
/**
 * Every file written in Pollen or Racket, from which the editor learns the project's tags. Large files and files that are not text are left out.
 */
export interface ProjectSourcesResult {
  files: {
    path: Path;
    content: string;
  }[];
}
export interface TotalEvent {
  seq: Seq;
  type: "total";
  /**
   * How many "rendered" events will follow.
   */
  pages: number;
}
export interface RenderedEvent {
  seq: Seq;
  type: "rendered";
  /**
   * The source.
   */
  path: Path;
  /**
   * What went wrong, or null.
   */
  error: string | null;
}
export interface DoneEvent {
  seq: Seq;
  type: "done";
}
export interface ServerStatusResult {
  /**
   * In milliseconds since 1970. Changes when server.restart is done.
   */
  startedAt: number;
  /**
   * The name of the project's directory.
   */
  project: string;
}
export interface NoParams {}
export interface FileReadParams {
  path: Path;
}
export interface FileReadResult {
  content: string;
  version: Version;
  /**
   * Whether document.build accepts this file.
   */
  buildable: boolean;
}
export interface FileWriteParams {
  path: Path;
  content: string;
  /**
   * The version this edit started from. null creates a new file. If the file on disk differs, nothing is written and the error code is "conflict".
   */
  baseVersion: Version | null;
}
export interface FileWriteResult {
  version: Version;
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
export interface DocumentBuildParams {
  path: Path;
  /**
   * Which of its targets to render a poly source to. null for the first, and for other documents.
   */
  target: Target | null;
}
export interface StartedEvent {
  seq: Seq;
  type: "started";
  version: Version;
}
export interface ConfigEvent {
  seq: Seq;
  type: "config";
  /**
   * The character that starts a command in this document.
   */
  commandChar: string;
  /**
   * The poly-targets of a poly source, such as post.poly.pm. Empty for other documents, which have one output.
   */
  targets: Target[];
}
/**
 * A function call written in the document is about to run. Calls inside pollen.rkt and uses of macros are not reported.
 */
export interface CallEvent {
  seq: Seq;
  type: "call";
  id: CallId;
  name: string;
  range: Range;
  args: Value[];
  kwargs: KeywordArg[];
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
export interface ReturnEvent {
  seq: Seq;
  type: "return";
  id: CallId;
  /**
   * Usually one; Racket functions may return any number.
   */
  values: Value[];
}
export interface RaisedEvent {
  seq: Seq;
  type: "raised";
  id: CallId;
  message: string;
}
/**
 * The recording limit was reached. The document keeps running, but later calls are not reported.
 */
export interface TruncatedEvent {
  seq: Seq;
  type: "truncated";
}
export interface PreviewEvent {
  seq: Seq;
  type: "preview";
  /**
   * The rendered file. Fetch it as /<path>?built to avoid rendering it again.
   */
  output: Path;
}
export interface BuildErrorEvent {
  seq: Seq;
  type: "error";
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
/**
 * Renders text that need not be saved, with an example put in it, and writes nothing.
 */
export interface DocumentPreviewParams {
  /**
   * The file that the text is for. It decides which pollen.rkt and template apply.
   */
  path: Path;
  text: string;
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
