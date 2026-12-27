# Design of the new editor

The new editor (`web/`) and its server API (`pollen-rock/rpc/`) replace the
editor in `editor/` and the `/rest` API. The goals, in order:

1. **Changes can be verified by a program**, so that people and coding agents
   can work on it safely. `raco test pollen-rock` checks the server, and
   `npm run check` in `web/` the editor, including against the real server.
2. **New features are easy to add.**
3. It shows what Pollen commands *do*: the arguments a command received and
   what it returned.
4. A project can be managed in the browser alone: writing, its files, its tag
   functions, and the server.

## Overview

    protocol/schema.json      every message; the only definition of the protocol
    pollen-rock/guard.rkt     decides which requests are allowed at all
    pollen-rock/rpc/          the server side
      files.rkt                 reads and changes files and directories
      watch.rkt                 project.watch: reports changes to files
      project.rkt               the whole project: its sources, cleaning, rendering; restarting
      build.rkt                 document.build: runs the worker, forwards its events
      preview.rkt               document.preview: asks the previewer
      process.rkt               starts and stops the processes that run the project's code
      trace/                    what runs in them
        worker.rkt                runs one saved document and records its calls
        previewer.rkt             renders text that is not saved; stays warm
        renderer.rkt              renders the pages of the project, one by one
        run.rkt                   what these three have in common, such as limits
    web/src/protocol/         generated types, and validation of what arrives
    web/src/core/             all behaviour, without browser or React
      workspace.ts              what is open and shown; everything the user can change
      tags.ts, library.ts       the index of tag functions and their uses
      help.ts, draft.ts         what to suggest while typing, and running it
      setup.ts, languages.ts    a project's settings, and what each file is written in
      paths.ts, listing.ts      sources and their output files, and what the side bar lists
      headings.ts               which tags make headings, which are bold while writing
    web/src/ui/               displays the state of core; little logic of its own
      motion.ts                 what glides and slides, besides the style sheet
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
- run an open document again when something it uses changes: its `pollen.rkt`, what
  that requires, a `template.*` above it, or a template that it names. This is read from the code. Files that
  are read while a document runs, and those in `setup:cache-watchlist`, are not
  noticed;
- keep the index of tags up to date.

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

## Previews of what is not saved

A suggestion, or what is in "Try it", is shown as it would look on its page.
`document.preview` takes the text of a document and an *example*, a command to put in
it, which is marked with an attribute. The whole document runs, for the same reason
as in tracing, but nothing is written.

A build takes about half a second, most of it for loading Racket, Pollen and the
project's code. The previewer is a process that stays, with all of that loaded, so
that only the document and its template run.

- Each preview gets a namespace of its own, in which the project's modules are
  compiled but have not run. Counters start anew, as in a build. The template gets
  another one, since in Pollen it does not see what the page did to them either.
- Nothing is read from the saved page, not even which template it uses. Autosave often
  has just written a command that is half typed, and that must not break the preview.
  Templates often ask for it by name, as in `(select-from-doc 'body here)`, and Pollen
  would then read the file; `page.rkt` gives them the text that is being edited.
- A template need not show the document at all. The example is then put at the end of
  the page, so that at least the page's styles apply to it.
- When any `.rkt` file of the project changes, or it runs too long (10 seconds) or
  crashes, the next preview gets a new process.
- One preview runs at a time. `core/draft.ts` waits for its turn in the browser, and
  then asks for the latest text only. So typing fast cannot pile up work, and what
  nobody looks at any more is not run.
- A page that is broken for another reason does not hide the example, which then
  runs on an empty page. To tell the two apart, the page runs once more without it.

**Markdown.** In both markup and Markdown, `doc` is an X-expression that the template
turns into HTML. But in Markdown (`.pmd`), Pollen first makes one text of everything
that commands give, and then parses that. So a tag that returns `(em "x")` puts
`'(em "x")` on the page, as words, and one that returns `"*x*"` or `"<em>x</em>"` puts
an element there. `raco pollen render` does the same. It follows that

- the mark around an example is HTML text. For a block it is two empty elements with
  the example between them, since Markdown is not read inside of an HTML block;
  `gather` in `previewer.rkt` then moves the example into the first;
- the details of a command say so when its result will show up as code;
- to match a page with its source, `core/match.ts` reads the elements in such strings.

**What this costs.** Before, documents ran only when saved. Now a document also
runs while one of its commands is being edited, and so do its side effects: one
that writes a file or uses the network does so for each suggestion looked at.
Moving the cursor still runs nothing.

To show one example alone, the rest of the page is hidden and not left out, so that
the page's styles apply to it as they would in place (`onlyExample`).

## Tags

The Tags screen and the suggestions come from an index of every tag function and
every use of one. `project.sources` sends the project's sources, and the browser
analyses them with the parser it has anyway. `project.watch` keeps it up to date, a
file at a time, or all at once when many files change.

Uses are grouped into *forms*: which arguments they have, not their values. The
definitions are found by reading the Racket code, not running it. So a function
made by a macro, or imported from a package, is known only by its uses.

## The server's own functions

**Reset cache** removes what Pollen has saved, as `raco pollen reset` does. A build can
save something there meanwhile, which makes that fail, so then it tries again for a few
seconds. Then the page is run again. **Restart**
replaces the process by a new one with the same number and arguments (`execv`), so
that whatever started it, a terminal or a script, still controls it. It does not
work on Windows. **Render project** continues after a page that fails, hangs or
crashes, and lists those at the end.

Racket does not keep the compiled `pollen.rkt` by itself, and compiling it took most
of a build after a clean: 1.6 seconds instead of 0.4. `trace/compile.rkt` keeps it in
`compiled/`, as `raco make` does. It does not look for changes in installed packages:
that took 37 ms, a third of each preview.

Pages that are opened directly are rendered in the server, one at a time. Rendering
two at once failed now and then before the project's code was loaded.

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

## Any Pollen project

The editor should work with every project, not only with those that look like ours. It
was tried on try-pollen, and its analysis on 22 other projects. What we learned:

- **Files are called by their names.** Listing pages by title was a mistake. Some projects
  set `title`, others `page-title`, a tag of their own, or nothing. And people number files
  to put them in order: by title, the 22 chapters of a book were in alphabetical order.
  The names are in the order of their numbers, with the source extension quiet, as in
  Pollen's dashboard.
- **What Pollen lets a project set, we read.** The command character and `poly-targets` are
  found in the `setup` submodule without running it (`core/setup.ts`). All projects that
  set them write them out. When a document runs, the server tells the real ones.
- **An output need not be a web page.** `x.poly.pm` has one for each target, and the output
  pane lets you choose. Web pages can be clicked and searched for what a command made; a
  PDF or image is shown as the browser does; all else, such as LaTeX or a feed, is text.
- **The `#lang` line decides what a source is**, before its extension, as in Pollen. A
  `feed.xml.pp` can be plain Racket, where `◊` means nothing (`dialectOf`).
- **Templates can have any name.** Those not called `template.*` are named in the metas of
  the sources that use them, and are found there.
- A pagetree is a source, but Pollen does not render it, so it has no output to show.

**We use the words of Pollen's documentation**: source file, output, target, template,
pagetree, markup, preprocessor, tag function, project server, reset. A word of our own
would be one more thing to learn, and could not be looked up. If the documentation has no
word for something, use a plain one.

Not covered: settings that are computed, `external-renderer` in previews, and the order
of `index.ptree`, which the file list could follow, as the dashboard does.

## Parsing

`core/parser.ts` finds commands while someone types, including in unfinished
text. It must agree with the reader that Pollen uses, so a test compares the two
on a list of cases and on 20,000 random strings. When you change the parser, run
that test; try more seeds than the one it uses.

## Languages

Commands can be in any kind of file: `a.css.pp`, `deploy.yaml.pp`, `a.html.pmd`. No
language knows `◊`, and one quote inside a command would colour the rest of the file
wrongly. A combined mode for each language, as the old editor had for a few, does not
scale. Instead, the parser of the language gets the text without the commands, with
every character at its place (`hostText` in `core/languages.ts`):

    a { color: ◊(f "}"); }  ◊when[x]{b { top: 0 }}
    a { color: xxxxxxxx; }           b { top: 0 }

A command without a body stands for a value, so it becomes a name. Of one with a body,
the body is left. The colours of commands are drawn over that. So every language that
CodeMirror knows works, about 150, told by the file's name without `.pp`.

- The command `◊(f)` may give half a string or a brace. We cannot know without running
  it, and then the colours after it are wrong.
- CodeMirror parses only what changed. But one `}` can change what is a command far
  away, so `HostParser` in `ui/languages.ts` keeps only the parts that look the same to
  the language. A test compares that with parsing anew.
- The languages are one file of 1.2 MB, loaded when a file needs one.

## Interface

The design was reviewed against two books: Krug's *Don't Make Me Think* and Tufte's
*Envisioning Information*. What came out of it holds for later changes too.

**Writing comes first.**

- The editor opens with the text alone. The page is one click away, beside the text or
  instead of it. There are no tabs for places to go: a tab is a document, and the tags
  and the server are reached from the side bar.
- What is not text goes away. The side bar makes room when a page is shown, and the
  controls fade while someone types. They come back when someone reaches for them, with
  the mouse where they are or with a shortcut, and not whenever the mouse moves.
- Text keeps its lines. Many people wrap theirs by hand, and in a narrower column each
  of those lines breaks twice. So the width is a number of characters, 80 unless someone
  sets another, and not of pixels. Beside a page the column is as wide as alone, and only
  slides: the page gets the rest of the window, but no less than two fifths of it.
- Two more things can go, each on its own, and both are remembered. "Focus on
  paragraph" dims the text around the cursor. "Maximize editing area" takes the side
  bar and the tabs away. They come in front of the text when the mouse goes to the edge
  of the window, so that nothing moves, and leave with it. A handle at each edge says so.
  It is always there, also while someone types, and the one at the top is never on the
  page, which can have any colour. Whether the page is shown is a separate question, with
  the same buttons as always.

**The document is the text of the file, always.** Every character of it is there, and
typing changes that character. A page is still a program, with several tags in a line,
so its source is not drawn as a page: it has one size and one typeface. Tags have a
quieter colour, except the one that the cursor is in, and only headings are bold, to find
one's way. We do not edit the rendered page, because a tag can be any function, and
nobody can tell what source would give a changed result.

- A project names its own tags, so a name does not tell what is a heading. `Headings`
  remembers which tags returned one when a document ran.

What we tried, and why it is gone:

- Drawing the text as on the page and hiding its tags. It is hard to tell whether the next
  letter is still in the style, above all where styles are nested.
- The same, with the tags that the cursor is in. To know how to draw a command, we
  looked for what it made on the rendered page and read its style there. But a function
  can put its text anywhere in what it returns, such as `(div (pre (code ...)) (p ...))`, or
  `root` can change it later. So it was right for most tags and wrong for some, and much
  code for that.
- Names of tags in the margin. They do not say which of several in a line they mean.

**Nobody should have to think about how the editor works.**

- One control for one question. How to show the page has two buttons, "Side by side"
  and "Output only". The one in use says its name and has a cross: the same click goes
  back to writing.
- An icon alone only where it is known, or where a picture says it: the view buttons
  are drawings of what they show. Each has a tooltip with its name and shortcut.
- Things look like what they are. The folder that shows the files is open while they are
  shown, and a folder in the list has an arrow, which files do not have.
- Open documents are names on the same paper as the text, in the place where one expects
  tabs. The one in front is marked if there are others, and can be closed at once; the
  others show their cross when pointed at. They used to be tabs of a folder on a
  coloured strip. That was easy to understand, but looked like a tool for programmers.
- What can be clicked looks like it. Commands have a dotted underline, so no text
  has to explain that they open.
- Name things by the user's problem, not by our parts. The server screen offers help
  under "A page looks wrong or out of date", not "cache management".
- Choosing beats remembering. While someone writes a command, offer the ways and
  values they have used before, not a signature to fill in.
- The interface and the editor each have a font in Settings, which is a list of names, as
  in CSS and in VS Code. We do not check that they exist: the first that does is used, and
  the usual ones come after them. The editor brings a second one of each, for those who
  prefer it. All source text has the editor's font, also code, and
  the pieces of it that the interface shows.
- There is no setting for the size of text. Browsers have one, and remember how far each
  site is zoomed. So sizes are relative to the browser's (`rem`), and never in pixels. On
  an iPad or iPhone they follow the size chosen for the whole device, and wherever there
  is a touch screen, files, tabs and buttons are at least 44 pixels high.
- What is rarely needed, such as colours, is in Settings and not in the way. The
  server is mentioned only when it is not running, and saving only when it failed.
- Output files are not in the side bar while their source is there. Nobody edits them.
  What Pollen renders comes first, under "Source files", with pagetrees. The rest, such
  as `pollen.rkt` and templates, is under "Other files".

**Show the data, next to what explains it.**

- A tag is shown by its results. One row for each *different* form, with how often it
  occurs: forty rows that look the same say less than one row and a "40".
- On the Tags screen, a source and its result are side by side. Seeing the
  results as HTML or X-expression is one switch for all of them, so that they can be
  compared.
- Label arguments where they are, with the values really used. A value looks like code
  and how often it occurs like a count (`×12`), or a number next to a number cannot be
  told apart. A blank value is called "empty".
- Offer an action only where it changes something, and say so when a result has nothing
  to see: many projects move `◊title` or `◊tags` from the text to a heading.
- Surfaces differ by a little grey, not by borders and boxes, and have no hue: green on
  every surface looked like the theme of a desktop. Green is for links and for what one
  can do. Line numbers are quiet. What frames the content must not compete with it: icons
  and labels are lighter than the text, and there are three sizes of corners.
- Yellow means one thing: the command at hand, its result, and the value being
  edited. It does not mean anything if it is also used elsewhere.

**Motion shows where something came from, or what changed.** Otherwise things stand still.

- What a click does is laid out at once, and only the drawing follows. So nobody waits for
  a movement, and a second click in the middle of one works. What answers a click takes
  0.12 seconds, what opens 0.22, and what goes to another place 0.32.
- What leaves is gone at once. What stays glides to close the gap, which shows it better.
- Nothing in the text moves while someone types. A test records all movements for that.
- Files, tabs and icons glide when something is added to them or removed (`useGlide`), and
  the marker of what is chosen slides from the last one (`useMarker`, in an element with the
  class `marked`). Both watch the elements, so a list needs one line to take part.
- When the page was rendered again, the paragraphs that changed fade in. Not in yellow,
  since they are not the command at hand.
- Only three things move by themselves: the logo while nothing is open, the dot of a file
  while it is saved, and the arrow of "Render again" while a page runs.
- Who asked their system for less motion gets none. The style sheet turns off its own, and
  the rest goes through `move` and `bringInSight` in `ui/motion.ts`.

## The built editor

`web/dist` is committed, because people install the Racket package without having
npm. The same sources always give the same files, so building again shows whether it
is up to date.

## Adding things

**A server method:** describe it in `protocol/schema.json`, run
`npm run generate`, and add it to `methods` in `rpc/main.rkt`, `Methods` in
`web/src/protocol/messages.ts`, and `core/api.ts`. Test it next to its Racket code
and in `tests/integration/server.test.ts`.

**Something the user can do:** add it to the list in `core/commands.ts`. That
gives it a shortcut and a place in the search box; `CommandButton` makes a button of
it. The behaviour belongs in `Workspace` or `DocumentSession`, where it can be tested
without a browser.

If it needs a path, a choice or a confirmation, add a kind of `Dialog` in
`workspace.ts`; `ui/Dialogs.tsx` has one component for each.

**Another view of a command:** `core/trace.ts` has the recorded calls and
`callsOf` finds those of a command. `ui/CommandCard.tsx` shows them in the text, and
`ui/TagsScreen.tsx` has the views of a result.

**Another language:** if CodeMirror does not know it, add it to `LANGUAGES` in
`ui/languages.ts`. Commands then work in it.

## Not done yet

This frontend is a prototype of the whole experience. What is missing:

- After deleting or renaming a poly source, its output files stay. The server cannot know
  the targets without running the project's code.
- "Render project" renders poly sources to their first target only, as `raco pollen render` does.
- Uploading files. `file.write` takes text, and images are not text.
- `raco pollen publish`. It deletes its destination first, which needs more care than
  a button.
- Restarting on Windows.
