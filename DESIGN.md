# Design of the new editor

The new editor (`web/`) and its server API (`pollen-rock/rpc/`) replace the
editor in `editor/` and the `/rest` API. The goals, in order:

1. **Changes can be verified by a program**, so that people and coding agents
   can work on it safely. `raco test pollen-rock` checks the server, and
   `npm run check` in `web/` the editor, including against the real server.
2. **New features are easy to add.**
3. It shows what Pollen commands *do*: the arguments a command received and
   what it returned.

## Overview

    protocol/schema.json      every message; the only definition of the protocol
    pollen-rock/guard.rkt     decides which requests are allowed at all
    pollen-rock/rpc/          the server side
      files.rkt                 reads and changes files and directories
      watch.rkt                 project.watch: reports changes to files
      build.rkt                 document.build: runs the worker, forwards its events
      trace/                    the worker: runs one document and records its calls
    web/src/protocol/         generated types, and validation of what arrives
    web/src/core/             all behaviour, without browser or React
    web/src/ui/               displays the state of core; little logic of its own
    web/fixtures/site/        the Pollen project that the tests use
    web/tests/integration/    core and server together, against the real server
    web/tests/e2e/            the whole application, in Chromium, Firefox and WebKit

Lint rules keep React and browser globals out of `core/`.

## Protocol

Each method is `POST /rpc/<method>` with a JSON body. Plain methods answer with
one JSON object. Streaming methods answer with one object per line as soon as
each is ready; empty lines are heartbeats. Closing the request cancels the work.
`document.build` always ends with `done` or `error`; `project.watch` never ends by
itself.

**Why JSON and not protobuf?** Strictness comes from the schema, not from the
encoding. TypeScript types are generated from it, the client validates every
message with it, and the integration tests run the real server through that same
client, so the two sides cannot drift apart unnoticed. Racket has little
protobuf support, and its values map naturally to JSON.

**Why not WebSocket?** One request with many responses is all we need, and
`fetch` does that without reconnecting or matching replies to requests.

**Versions.** A file's version is the hash of its contents. `file.write` names
the version it started from and is refused if the file has changed since.
Modification times are not used because edits within one second look the same.
Hashing is cheap: 0.05 ms per save of a 10 KB document, 4 ms for 1 MB. The editor
saves 0.8 seconds after typing stops, and the build that follows takes about half
a second, so that is the cost to watch.

**Changing files.** `file.write` without a version and `entry.move` refuse if the
path is taken, so neither replaces anything. `entry.delete` is permanent, and the
editor asks first. Both can also delete the file rendered from a source
(`deleteOutput`), which is a setting in the editor, on by default. There is no
trash: writing in Pollen is programming, and we expect people to keep their
projects in git.

**Watching.** `project.watch` compares the whole project with a second ago, every
second. For 900 files that takes 5 ms, about 0.5% of a processor, and unlike the
systems' own notifications it works the same everywhere.
Hidden files, `compiled` and `node_modules` are left out, and links to directories
are not followed. The editor uses it to

- keep the file tree up to date;
- show a new version of the open file, keeping cursor and undo, unless there are
  unsaved edits, which then conflict as usual;
- run the open document again when a `pollen.rkt` or `template.*` above it
  changes. That goes by name: files that `pollen.rkt` requires, and those in
  `setup:cache-watchlist`, are not noticed.

It watches only while its page is visible, because browsers allow about six
connections to a server, and each watching page takes one.

**Positions** count Unicode code points, as Racket does, with a line break as
one. JavaScript counts differently; `core/positions.ts` converts.

## Tracing

`document.build` runs the saved document once and records each function call
written in it. The worker takes what Pollen's reader produces and replaces the
module language with `trace/traced-lang.rkt`, which is the same except that
function application (`#%app`) reports the call. This was chosen because:

- The whole document runs, so a command sees the definitions, counters and metas
  before it. Evaluating a command alone would give wrong answers.
- Racket expands macros first, so macros work, and are not taken for functions.
  The price is that uses of macros, such as `◊when/splice`, are not reported.
- Moving the cursor never runs code. It only looks up what was recorded.

A command may have no recorded call (a macro, a plain value, never reached) or
many (a loop). What a function returns is not always what ends up on the page:
`root` can still change it. The interface says "Returned" for that reason.

Things that went wrong in experiments, and what handles them now:

| Problem | Answer |
|---|---|
| Endless loops, `(exit)`, running out of memory | The document runs in its own process, with limits on time and memory |
| Racket's web server kills the thread of a request whose client left, without running its cleanup | A second thread waits for that and stops the process (`build.rkt`) |
| The web server closes connections that are quiet for 60 seconds | A heartbeat every second, which is also how a departed client is noticed |
| A loop recorded 76 MB of calls in 5 seconds | Recording stops after 2,000 calls or 4 MB; the document runs on |
| Pollen's render cache knows a file by its path and its time in whole seconds. A quick second save previewed the first, and a renamed file previewed the one that had the name before | `file.write` and `entry.move` give the file a time not used before (`touch` in `files.rkt`) |

The page is rendered after the trace, so a document runs twice per build, and so
do its side effects.

## Security

The server changes files and runs code, so it must obey only its user.
`guard.rkt` sees every request, including those to the old API:

- By default only this machine can connect. `--public` opens it to the network,
  without any login.
- The `Host` header must name this machine, which stops DNS rebinding.
- API requests from pages of other sites, or other ports, are rejected.
- Paths must stay inside the project. Symbolic links in the project are followed:
  whoever put them there is trusted.

The worker is **not** a sandbox. A document can do whatever its author can, as
with `raco pollen`. Do not open projects you do not trust.

The preview has the same origin as the editor, so scripts in the project's pages
could use the API. They come from the same author as code that already runs here.

## Parsing

`core/parser.ts` finds commands while someone types, including in unfinished
text. It must agree with the reader that Pollen uses, so a test compares the two
on a list of cases and on 20,000 random strings. When you change the parser, run
that test; try more seeds than the one it uses.

## Adding things

**A server method:** describe it in `protocol/schema.json`, run
`npm run generate`, and add it to `methods` in `rpc/main.rkt`, `Methods` in
`web/src/protocol/messages.ts`, and `core/api.ts`. Test it next to its Racket code
and in `tests/integration/server.test.ts`.

**Something the user can do:** add it to the list in `core/commands.ts`. That
gives it a shortcut and a button in a toolbar. The behaviour belongs in `Workspace` or
`DocumentSession`, where it can be tested without a browser.

If it is about a file, act on `selected` in the workspace's state. If it needs a
path, or a confirmation, add a kind of `Prompt`; `ui/PromptForm.tsx` shows any of them.

**Another view of a command:** `core/trace.ts` has the recorded calls and
`callsOf` finds those of a command. `ui/Inspector.tsx` is the only view so far.

## Not done yet

These wait for the redesign of the frontend:

- Dragging files in the tree, copying and uploading them.
- What the old editor has and this one lacks: highlighting of other languages and
  of Racket code, automatic closing of braces, hiding or resizing panes, and
  finding selected preview text in the source.
- `web/dist` is not committed, so the Racket package does not include the new
  editor. That has to change before it replaces the old one.
