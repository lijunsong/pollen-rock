# Pollen Rock

A local web server (Racket) and in-browser editor (TypeScript) for
[Pollen](https://docs.racket-lang.org/pollen/) projects. The goals, in order:

1. Changes can be verified by a program, so that people and agents can work on it safely.
2. New features are easy to add.
3. The editor shows what Pollen commands *do*: what each was given and what it returned.
4. A project can be managed in the browser alone: its text, files, tag functions and server.

**The source is the source of truth.** This file and [web/AGENTS.md](web/AGENTS.md) have only
what the code cannot tell: rules, and decisions with their reasons. How something works is
explained in comments next to it, so read those before you change it. If the code differs from
what a file here describes, believe the code and correct the file. Code that breaks a rule is a
bug. Do not undo a decision without knowing its reason, and when one changes, change it here.

| Directory | What it is |
|---|---|
| `pollen-rock/` | The server. `rpc/` is the API of the editor. `handlers/` is the REST API at `/rest`, which is deprecated |
| `protocol/` | The schema of every message between the editor and the server |
| `web/` | The editor, at `/editor` |

**Read [web/AGENTS.md](web/AGENTS.md) before you change how something looks, moves, is laid out
or is worded.**

## Commands

`raco` is for Racket and `npm` for TypeScript; neither runs the other's tests. Both of these
must pass before work is done:

    raco test pollen-rock          # in the repository root: all Racket tests
    cd web && npm run check        # all TypeScript checks and tests

In `web/`:

    npm install && npx playwright install   # once
    npm run check:types    # tsc
    npm run check:lint     # eslint
    npm run check:unit     # vitest: unit tests, and integration with the real server
    npm run check:e2e      # Playwright, on the last `npm run build`
    npm run build          # `dist` is committed: build before you commit web/
    npm run generate       # after changing the protocol's schema

One test: `raco test <file>`, `npx vitest run -t 'part of its name'` or
`npx playwright test --project=webkit -g 'part of its name'`.

To run the server from this checkout (`raco pollen-rock` runs whichever version is installed
as a package, which may be another one):

    raco make pollen-rock/main.rkt     # after each change, or every start and build is slow
    racket pollen-rock/main.rkt --start-dir <a copy of a project>

## Safety

This server edits files and runs code on the user's machine, so it must obey only its user.

- Every request goes through the guard, which stops pages of other sites. Do not add a way
  around it, and do not send `Access-Control-Allow-Origin`.
- Paths from a client are checked before use, and must stay inside the project.
- Never overwrite or delete a user's file silently. Writes name the version they started
  from, moves refuse to replace, and deleting asks first, because it is permanent. Whatever
  changes files does so under the lock of the project, one change at a time.
- The project's code runs only in processes of its own, within limits on time and memory,
  and only when
  - someone sees what a document gives (its output, or the details of a command), and it
    was saved or the server learned of another change in the project;
  - the user asks, such as with "Render project";
  - a command is being edited, after a short pause in typing: a suggestion, or
    a change tried on the Tags screen, runs in its page without being saved;
  - a use of a tag is picked on the Tags screen, or the first one when a tag is opened;
  - an output is opened directly, by its address.

  Never because the cursor moved. The deprecated REST API still
  runs `pollen.rkt` in the server, for `/rest/config` and `/rest/tags`; do not add to that.
- Those processes are not a sandbox. A document can do whatever its author can, and scripts
  in its pages have the same origin as the editor. We accept that, because the author's code
  runs here anyway.
- Test on a copy of a project, never on a real one: rendering writes files.

## Decisions

**Protocol.** The editor is used on phones, over connections that are slow and break, and on
projects with tens of thousands of files.

- What is sent depends on what someone looks at, never on the size of the project. Measure it
  with `node web/scripts/bench.mjs`.
- One stream tells a client all that changes by itself, as differences between states. A new
  thing that changes is a part of that state, not another stream.
- Asking again must be harmless, since an answer can get lost.
- JSON, not protobuf: the strictness comes from the schema, which both sides are tested
  against, and Racket has little support for protobuf. `fetch`, not WebSocket: one request
  with many responses is all we need.

**The disk.** The server has a picture of the project in memory. It looks at the disk only
when someone gives a reason, such as loading the editor, unfolding a directory, saving or
"Render again", and then only at what that is about; loading the editor and rendering the
project are the only reasons to look at every file.

- So the picture can be old, and nothing that changes a file may rely on it.
- We tried looking at every file once a second, which was too slow for large projects, and
  notifications of the operating system, which miss changes on every platform.
- Which files a page depends on cannot be known, because its code can read any. So any change
  in the project runs the visible page again, and "Render again" uses nothing that was kept.
- So a tag function that is edited in another program changes the page only at the next reason
  to look. Reconsider that if watching files becomes reliable (Windows need not be), or if we can
  know what a page depends on.
- What is kept in memory is kept with what it was made of (a version or a stamp), and
  compared before use. Never write such things into the project, where git would list them.
- There is no trash, no undoing of a deletion and no history of versions. Writing in Pollen is
  programming, and we expect projects to be in git.

**Running documents.**

- To show what a command does, the whole document runs. Alone, a command would not see the
  definitions, counters and metas before it.
- What a function returned need not be what is on the page, since `root` can change it. The
  interface says "Returned" for that reason. Uses of macros are not recorded.
- Pollen's own render cache misses changes to files that `pollen.rkt` requires or reads, so
  what the editor shows is rendered without it. "Render project" does use it.
- Nothing that must be finished may belong to the thread of a request: the web server kills
  that thread without cleanup when the client leaves.

**Any Pollen project.** The editor has to work with every project, not only with those that
look like ours.

- Files are listed by name. Titles were a mistake: projects set them in different ways or not
  at all, and people number files to put them in order.
- Tags are found by reading code, never by running it. So a function that a macro makes, or a
  package provides, is known only by its uses.
- What learns from a project is tried on several that are unlike each other, such as a blog, with a
  tag for each title and date, and a book, with metas, numbered chapters and poly sources.
- Names of tags mean nothing by themselves: a project chooses its own. An output need not be a web
  page.
- Use the words of Pollen's documentation, such as source file, target, pagetree and tag
  function. If it has none for something, use a plain word.
- In Markdown sources, Pollen turns what commands give into text before it parses that. So a
  tag that returns an X-expression shows up as code there, also with `raco pollen render`.

**Commands in any language.** The parser of a file's language gets the text with the commands
blanked out, instead of a combined mode for each language, which does not scale.

## Racket

- **Every function at the top level of a module uses `define/contract`**, and
  every struct `struct/contract`. A test enforces this. Local functions and helpers in
  `(module+ test ...)` do not need contracts. Macros cannot have one; explain those in a
  comment.
- Make contracts say something. Prefer `(listof path?)` to `list?`, name the shapes that
  recur, and use `any/c` only for what can truly be any value.
- A contract violation means a bug in our code. Bad input from a client is not one: the
  parameters of each method are checked where requests arrive, and reported as errors. The
  functions behind can then have strict contracts.
- Put unit tests in `(module+ test ...)` next to the code. A change to the server
  is tested here, even if the TypeScript integration tests also cover it.

## TypeScript

- `strict` and more is on. No `any`, no `!`, no `as` to silence the compiler. Data from
  outside is validated against the schema when it arrives.
- Behaviour goes in `web/src/core/`, which knows nothing of React, CodeMirror or the browser,
  and whose exported functions declare their return types (both enforced). Components in
  `web/src/ui/` display its state.
- Model states as unions, and end a `switch` over one with `satisfies never`, so
  that the compiler points out every place a new case has to be handled.
- What a user can do is a command in the list of commands, not a handler in a component.
  That gives it a shortcut and a place in the search box.
- The protocol's schema comes first: change it, generate the types, then change both sides.
  Never edit generated types.

## Testing

- A bug fix comes with a test that fails without it.
- Prefer the real thing: integration tests run the real server on a copy of the fixture
  project. Fake the server only to control timing or failures.
- The editor's parser is compared with Pollen's own reader. If they disagree, ours is wrong.
- In browser tests, find elements by role and name, as a user would. Wait for
  something to appear; never for a fixed time.

## Style

- Comments say why, or what is surprising. Names say what. A reason that concerns one place
  in the code belongs there.
- Add a dependency only if it saves real work.

## Pull requests

- `info.rkt` names the oldest version of Racket that we support. Before you push, install the package
  from a clean clone and run `raco test -p pollen-rock` on that one and on the latest.
  A package that installs can still be broken: a function that is new, or returns something else,
  shows only when it runs.
- CI (`.github/workflows/ci.yml`) does the same for every pull request, runs `npm run check`, and
  fails if `web/dist` is not what the sources build. When the oldest version changes, change it there too.
- Commit messages say what changed and why, and nothing else: no `Co-Authored-By` or similar lines.

## To remove in 0.9

The REST API at `/rest`. Nothing here uses it any more, but it was documented for other programs, so
0.8 only says that it is deprecated. Until then, add nothing to it and build nothing on it. With it go:

- `handlers/`, `restful.rkt` and what only they use in `http-util.rkt`; the `/rest` routes in `main.rkt`
  and `"rest"` in `guard.rkt`. The logger called `rest` stays, since `rpc/` uses it, but needs another name.
- Its tests in `tests/test.rkt` and `web/tests/integration/server.test.ts`. Keep those for pages that are
  opened directly.
- What `pollen-rock.scrbl` marks with `TODO(0.9)`, with `net-doc` in `info.rkt`, and the note in the README.

## Known gaps

- After deleting or renaming a poly source, its output files stay: the server cannot be sure of
  the targets without running the project's code.
- "Render project" renders poly sources to their first target only, as `raco pollen render` does.
- Previews ignore `external-renderer`, and settings that a project computes are not found.
- The list of files does not follow the order of `index.ptree`, as Pollen's dashboard does.
- Files that are not text cannot be uploaded.
- There is no `raco pollen publish`. It deletes its destination first, which needs more care
  than a button.
- The server cannot restart itself on Windows.
