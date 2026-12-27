# Pollen Rock

A local web server (Racket) and in-browser editor (TypeScript) for
[Pollen](https://docs.racket-lang.org/pollen/) projects. Read
[DESIGN.md](DESIGN.md) before changing the new editor or its API: it records why
things are the way they are, including what failed.

| Path | What it is |
|---|---|
| `pollen-rock/` | The server. `rpc/` is the new API, `handlers/` the old `/rest` one |
| `protocol/schema.json` | Every message between the new editor and the server |
| `web/` | The new editor, at `/next/` |
| `editor/` | The old editor, at `/editor`. Being replaced: fix bugs, add no features |

## Commands

`raco` is for Racket and `npm` for TypeScript. Keep them separate: npm scripts do
not run Racket's tests. Both of these must pass before work is done:

    raco test pollen-rock          # in the repository root: all Racket tests
    cd web && npm run check        # all TypeScript checks and tests

Single Racket files: `raco test pollen-rock/guard.rkt`.

In `web/`:

    npm install && npx playwright install   # once
    npm run check:types    # tsc
    npm run check:lint     # eslint
    npm run check:unit     # vitest: unit tests, and integration with the real server
    npm run check:e2e      # Playwright, on the last `npm run build`
    npm run build          # `dist` is committed: build before you commit web/
    npm run generate       # after changing protocol/schema.json

One test: `npx vitest run -t 'part of its name'` or
`npx playwright test --project=webkit -g 'part of its name'`.

To run the server from this checkout:

    raco make pollen-rock/main.rkt     # after each change, or every start and build is slow
    racket pollen-rock/main.rkt --start-dir <project>

`raco pollen-rock` runs whichever version is installed as a package, which may be
another one.

## Racket

- **Every function at the top level of a module uses `define/contract`**, and
  every struct `struct/contract`. `tests/check-contracts.rkt` enforces this.
  Local functions and helpers in `(module+ test ...)` do not need contracts.
- Make contracts say something. Prefer `(listof path?)` to `list?`, name the
  shapes that recur (`project-path/c`, `version/c`, `error-code/c`), and use
  `any/c` only for what can truly be any value, such as a traced argument.
- A contract violation means a bug in our code. Bad input from a client is not
  one: `rpc/main.rkt` lists a check for each parameter of each method, which
  reports it with `fail`. The functions behind it can then have strict contracts,
  such as `project-path/c`.
- Put unit tests in `(module+ test ...)` next to the code. A change to the server
  is tested here, even if the TypeScript integration tests also cover it.
- `define/contract` cannot annotate macros; explain those in a comment.

## TypeScript

- `strict` and more is on. No `any`, no `!`, no `as` to silence the compiler.
  Data from outside goes through `parseMessage`, which checks it.
- Exported functions in `core/` declare their return types (enforced).
- Behaviour goes in `src/core/`, which knows nothing of React, CodeMirror or the
  browser (enforced). Components in `src/ui/` display its state.
- Model states as unions, and end a `switch` over one with `satisfies never`, so
  that the compiler points out every place a new case has to be handled.
- What a user can do is a command in `core/commands.ts`, not a handler in a
  component.
- Before changing how something looks or is worded, read "Interface" in DESIGN.md.

## Protocol

`protocol/schema.json` comes first: change it, run `npm run generate`, then
change both sides. Never edit `types.gen.ts`.

- What changes by itself is a part of the state in `rpc/sync.rkt`, not a new stream.
- What is sent must not grow with the project. Measure it: `node web/scripts/bench.mjs`.
- Do not look at the disk without a reason that DESIGN.md lists, and never at all files
  because of one. The picture of the project (`rpc/picture.rkt`) can be old, so nothing that
  changes a file may rely on it.
- What the server keeps in memory is kept with what it was made of (a version or a
  stamp), and compared before use. Never write such things into the project.

## Testing

- A bug fix comes with a test that fails without it.
- Prefer the real thing: integration tests run the real server on a copy of
  `web/fixtures/site`. Fake the server only to control timing or failures, as in
  `document.test.ts`, with `core/fakeApi.ts`.
- `core/parser.ts` is compared with Pollen's own reader. If they disagree, ours
  is wrong.
- In browser tests, find elements by role and name, as a user would. Wait for
  something to appear; never for a fixed time.

## Safety

This server edits files and runs code on the user's machine.

- Every request goes through `guard.rkt`. Do not add a way around it, and do not
  send `Access-Control-Allow-Origin`.
- Paths from a client are checked before use: `check-path` in `rpc/main.rkt`.
  Functions that take a path have `project-path/c` in their contract.
- Never overwrite or delete a user's file silently. Writes name the version they
  started from, moves refuse to replace, and deleting asks first, because it is
  permanent. Anything that changes files goes through `exclusively` in `rpc/lock.rkt`.
- The project's code runs only in processes of its own (`rpc/process.rkt`), within
  limits on time and memory, and only when
  - someone sees what a document gives (its output, or the details of a command), and it
    was saved or the server learned of another change in the project;
  - the user asks, such as with "Render project";
  - a command is being edited, after a short pause in typing: a suggestion, or
    a change tried on the Tags screen, runs in its page without being saved;
  - a use of a tag is picked on the Tags screen, or the first one when a tag is opened.

  Never because the cursor moved. The old API and pages opened directly still
  render in the server; do not add to that.
- Test on a copy of a project, never on a real one: rendering writes files.

## Style

- Comments say why, or what is surprising. Names say what.
- Add a dependency only if it saves real work.
- When a decision in DESIGN.md changes, change DESIGN.md with it.
