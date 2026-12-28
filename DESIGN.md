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
      sync.rkt                  project.sync: tells each client what is new to it
      picture.rkt               what the project looks like, as of the last look
      parallel.rkt              reads several files at once
      source.rkt                what one file says about tags
      index.rkt                 the tags of the whole project
      files.rkt                 reads and changes files and directories
      lock.rkt                  one change at a time
      project.rkt               the whole project: finding, cleaning, rendering; restarting
      build.rkt                 runs the documents that clients show, keeps what came of it
      compress.rkt              gzip, also for a stream
      preview.rkt               document.preview: asks the previewer
      process.rkt               starts and stops the processes that run the project's code
      trace/                    what runs in them
        worker.rkt                runs saved documents and records their calls; stays warm
        previewer.rkt             renders text that is not saved; stays warm
        renderer.rkt              renders the pages of the project, one by one
        render.rkt                renders a page from any text, without Pollen's cache
        run.rkt                   what these have in common: limits, a clean start for each run
    pollen-rock/static.rkt    sends the editor and the pages, once
    web/src/protocol/         generated types, and validation of what arrives
    web/src/core/             all behaviour, without browser or React
      workspace.ts              what is open and shown; everything the user can change
      route.ts                  what of that is in the address of the page
      sync.ts, api.ts           what the server knows, over broken connections; its methods
      document.ts               an open file: saving it, and what came of running it
      tags.ts, library.ts       the tags, and the details of those that were asked for
      listing.ts                a long list, of which the server sends the next few when asked
      help.ts, draft.ts         what to suggest while typing, and running it
      languages.ts, paths.ts    what each file is written in, and its output
      headings.ts               which tags make headings, which are bold while writing
    web/src/ui/               displays the state of core; little logic of its own
      motion.ts                 what glides and slides, besides the style sheet
      address.ts                keeps the address of the page and the workspace the same
    web/fixtures/site/        the Pollen project that the tests use
    web/tests/integration/    core and server together, against the real server
    web/tests/e2e/            the whole application, in Chromium, Firefox and WebKit
    web/scripts/bench.mjs     what each step costs on a slow network, in bytes and time

Lint rules keep React and browser globals out of `core/`.

## Protocol

The editor is used on phones, with connections that are slow and break, and on
projects with tens of thousands of files. So what is sent must depend on what someone
looks at, and never on the size of the project; and a broken connection must cost
nothing but the time to make another.

Each method is `POST /rpc/<method>` with a JSON body and answers with one JSON object.
Only `project.sync` keeps on answering, with one object per line. Everything is
compressed.

**One stream for all that changes.** The client says in `project.sync` what it looks at:
the directories that are unfolded and the documents that are open. The server answers with
all that the client needs to know of these and of the project, as one *state*: entries,
versions of files, settings, a line for each tag, builds, and the server's own. After that
it sends only differences.

- Each event has a token, which names the state that it leads to. The server remembers
  the last 256 states. A client that comes back names the one it has and gets the
  difference, whatever it missed. If the server does not know the token, the client gets
  everything. So there is no list of events that could have a gap. A test makes random
  changes and loses random answers, and compares each client with one that starts anew.
- A client that looks at something else asks anew with its token. The old stream is ended
  by the server, so that the connection can be used again.
- The first event tells what is in memory. If the client was just loaded, the server looks
  at the files meanwhile, and what has changed follows. Waiting for that made opening the
  editor slower than the network did, in a project of 10,000 pages.
- If nothing happens, the server sends an empty line every 10 seconds. After 25 seconds
  of silence the client connects again: mobile connections die without a word.
- Only pages that are visible keep a stream. A page that is hidden loses nothing by that.

**Asking again must be harmless.** Methods that only read are tried again when the
connection breaks. The others are not, except for saving. `file.write` sends what was
replaced, not the file, and names the version that it was made from. If the answer to one
got lost, the next is refused, and the client finds its own text on disk: that was not a
conflict.

**What the browser keeps.** The files of the editor have their hash in their names, and are
never asked for again. All others have an `ETag`. The address of a page in the preview has
its version, so it is loaded again only if it is different.

**What this gave**, with 10,000 pages, a round trip of 150 ms and 1.6 Mbit/s
(`node web/scripts/bench.mjs`). Before, the browser got all sources and found the tags itself.

| | Before | Now |
|---|---|---|
| First visit, until the files are listed | 252 s, 48.7 MB | 2.6 s, 0.3 MB |
| Another visit | 252 s, 48.7 MB | 0.4 s, 3 KB |
| Unfolding a directory | 0.24 s, 5 KB | 0.26 s, 2 KB |
| Coming back after a broken connection | 0.8 s, 293 KB | 0.2 s, 1 KB |
| Someone else changes a file in the editor | 244 s, 46 MB | 0.1 s, less than 0.1 KB |
| Saving after a word | 1.4 s, 36 KB | 1.5 s, 1.2 KB |

What takes one round trip cannot be faster than that, and most of the time until something
is saved is the pause of 0.8 seconds in typing.

**Why JSON and not protobuf?** Strictness comes from the schema, not from the
encoding. TypeScript types are generated from it, the client validates every
message with it, and the integration tests run the real server through that same
client, so the two sides cannot drift apart unnoticed. Racket has little
protobuf support, and its values map naturally to JSON.

**Why not WebSocket?** One request with many responses is all we need, and
`fetch` does that without reconnecting or matching replies to requests.

**Versions.** A file's version is the hash of its contents. `file.write` names
the version it started from and is refused if the file has changed since.
Hashing is cheap: 0.05 ms per save of a 10 KB document, 4 ms for 1 MB. The editor
saves 0.8 seconds after typing stops.

**Changing files.** `file.write` without a version and `entry.move` refuse if the
path is taken, so neither replaces anything. `entry.delete` is permanent, and the
editor asks first. Both can also delete the file rendered from a source
(`deleteOutput`), which is a setting in the editor, on by default. There is no
trash: writing in Pollen is programming, and we expect people to keep their
projects in git.

**What the server knows of the files.** `picture.rkt` keeps one picture of the project for all
clients: the state of each file, the names in each directory, and the index of tags. It is
only in memory. Nothing is written to the project, where git would list it.

Nobody watches the disk. The picture follows what the editor changes, and what other
programs change shows when someone gives a reason to look:

| What happens | What is looked at |
|---|---|
| A document is saved | That file, whose content is compared with the version that the change is to |
| Something is made, moved or deleted in the editor | What that touches |
| The editor is loaded, or "Render project" starts | The state of every file. Those that changed are read |
| A directory is unfolded; for the root, "Source files" or "Other files" | Its names, and the states of its files |
| "Render again", or a page ran and was not the version that we knew | That page, so its text in the editor follows |
| A client comes back after a broken connection, or to its window | Nothing. What it missed is in memory |
| Another program changes something | Nothing, until one of the above |

So what is on the screen can be old, and that is all that can go wrong: **a save never
overwrites what another program wrote**, because it compares the file itself. If it is
refused, the user chooses which version to keep, and undo brings back the other one. A
page that looks old is rendered again with "Render again".

What this replaced, and what else we tried:

- Looking at every file once a second. It missed nothing, but asked for 10,000 states each
  time, and at each save, mostly for no change. A save now makes 15 requests to the disk.
- Notifications of the operating system. Through Racket, those of a Mac do not tell of a
  change to a file in a directory that is watched, those of Linux miss files that are moved
  out, and on Windows there can be about 60. Whoever misses one is wrong for good.
- Working out which files a page depends on. Its code can read any file, so what is found
  by reading the code is incomplete, and what Racket knows is not made for others to use.

How a look works:

- A file is read again when its *stamp* differs: size, inode, and the times of its last
  modification and of its last change, in nanoseconds. That last one cannot be set, so it also gives
  away files that got an old time from `git`, `cp -p` or `touch`. Windows does not have it:
  there, a file with another content but the same size and time is not noticed.
- Some systems count time in large steps. A file that was read within 2.5 seconds of its last
  change could change again without another stamp, so the next look reads it again.
- What was read is known by the hash of its contents. What was made of it is kept with
  that, so it cannot be out of date.
- After the server starts, or when many files change at once, clients see the files at once,
  and the tags when all are read. With 10,000 pages that is after 0.5 and 3 seconds: files
  are read by up to four threads (`parallel.rkt`), since most of it is parsing. Open
  documents are read first. Files not read yet are listed in the picture (`unread`).
- One thread does all looking, and answers questions in turn. So whoever waits for a look
  has everything that was asked for before.

Hidden files, `compiled` and `node_modules` are left out, and links to directories
are not followed, unless someone opens one.

**Positions** count Unicode code points, as Racket does, with a line break as
one. JavaScript counts differently; `core/positions.ts` converts.

## Builds

Nobody waits for a build. A client says which documents it shows, and their builds are a part
of the state that `project.sync` tells. So a build goes on while a client is away, two
clients that show the same document share one, and saving takes one request.

A page runs only while someone sees what it gives: its output, or the details of one of its
commands. Then it runs when it is saved, and when the server learns that any other file of
the project has changed, except for files that Pollen makes. Which of them a page uses
cannot be known, so this runs it too often rather than too rarely. What a page reads from
elsewhere is not noticed at all. "Render again" (`document.build`) is for that, and for all
that looks wrong: it uses nothing that was kept, and a new process.

The result is kept until then, so showing a page again costs nothing.

**The process stays.** Starting one means loading Racket and Pollen, which reads 1,000
files. Now that is done once. A page of the test project took 565 ms and 15,000 requests to
the disk, and takes 65 ms and 1,500. Each run has a namespace of its own, in which the
project's code starts anew, and its own threads, parameters and environment
(`for-each-request` in `trace/run.rkt`), so one run does not see another. A process that took
too long or crashed is not used again, and if one crashes that ran other pages before, a
new one tries once more.

**Without Pollen's cache.** Pollen renders a page again only if files changed that it knows
of, and does not know those that `pollen.rkt` requires indirectly or reads.
`trace/render.rkt` therefore does the last step itself: it finds the template as Pollen
does and applies it to what the traced run gave. So a document runs once per build, where it
ran twice before. The output of 513 pages of a blog was the same as Pollen's, byte for byte.
A project with an `external-renderer` still gets Pollen's own rendering, and runs twice.

## Tracing

A build runs the saved document once and records each function call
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
| Racket's web server kills the thread of a request whose client left, without running its cleanup | Nothing that must be finished belongs to a request: changes, builds and looking at the project have threads of their own |
| The web server closes connections that are quiet for 60 seconds | An empty line every 10 seconds, which is also how a departed client is noticed |
| Racket compiles a file again if what it requires was compiled later, in whole seconds. What another program changes twice in a second could stay old for good | While that second lasts, what was compiled gets an older time (`trace/compile.rkt`) |
| A loop recorded 76 MB of calls in 5 seconds | Recording stops after 2,000 calls or 4 MB; the document runs on |
| Pollen's render cache knows a file by its path and its time in whole seconds. A quick second save rendered the first, and a renamed file the one that had the name before. Pages opened directly and "Render project" still use that cache | `file.write` and `entry.move` give the file a time not used before (`touch` in `files.rkt`) |

## Previews of what is not saved

A suggestion, or a use on the Tags screen, is shown as it would look on its page.
`document.preview` takes how the text of a document differs from what is on disk, and an *example*, a command to put in
it, which is marked with an attribute. The whole document runs, for the same reason
as in tracing, but nothing is written.

The previewer is a process that stays, as that of builds does, and renders the same way.

- The template gets a namespace of its own, since in Pollen it does not see what the page
  did to variables of the project either.
- Nothing is read from the saved page, not even which template it uses. Autosave often
  has just written a command that is half typed, and that must not break the preview.
  Templates often ask for it by name, as in `(select-from-doc 'body here)`, and Pollen
  would then read the file; `page.rkt` gives them the text that is being edited.
- A template need not show the document at all. The example is then put at the end of
  the page, so that at least the page's styles apply to it.
- When it runs too long (10 seconds) or crashes, the next preview gets a new process.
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

**What this costs.** A document also
runs while one of its commands is being edited, and so do its side effects: one
that writes a file or uses the network does so for each suggestion looked at.
Moving the cursor still runs nothing.

To show one example alone, the rest of the page is hidden and not left out, so that
the page's styles apply to it as they would in place (`onlyExample`).

## Tags

The Tags screen and the suggestions come from an index of every tag function and
every use of one. The server makes it (`source.rkt`, `index.rkt`), with the reader that
Pollen itself uses. It was in the browser before, which therefore needed every source.

- The client always has a short line for each tag, which is enough to suggest names. It asks
  for the details of a tag (`tags.read`) when they are needed, and before that for those of
  the 30 that are most likely. Each has a version, so none is asked for twice.
- The index changes a file at a time. A test makes 400 random changes and compares it after each
  with one that was made from nothing.

- Details have the first three uses of each form, so that a tag shows without a request for each
  form, and never all, of which there can be thousands. Who wants to see those gets at most 100
  at a time (`tags.uses`): all, those of a form, or those that gave a value to an argument. The
  same goes for the values that an argument was given (`tags.given`), each with its first three uses.
- Of a value longer than 200 characters, the index has the start and a digest. It is listed, but
  not suggested while someone types, since they could not choose all of it.
- Each line written above a use moves it. That alone does not give a tag another version, or
  each save would send the details of most tags again.

Uses are grouped into *forms*, as the calls of a function would be: which named arguments they
have, how many others, and whether there is text in braces. Not their values, nor whether one is
a string or a name: that made two ways of `◊link["…"]{…}` and `◊link[home]{…}`, which no one
would call different, and each value shows it already. The
definitions are found by reading the Racket code, not running it. So a function
made by a macro, or imported from a package, is known only by its uses.

## The server's own functions

**Reset cache** removes what Pollen has saved, as `raco pollen reset` does. A build can
save something there meanwhile, which makes that fail, so then it tries again for a few
seconds. Then the page is run again. **Restart**
replaces the process by a new one with the same number and arguments (`execv`), so
that whatever started it, a terminal or a script, still controls it. It does not
work on Windows. **Render project** continues after a page that fails, hangs or
crashes, and lists those at the end. It takes what Pollen has cached, which makes it
fast when little changed. But Pollen compares only the times of the source, its template,
`pollen.rkt` and what `cache-watchlist` names. A page stays as it was if what changed is a
file that it reads, or a module that `pollen.rkt` requires. **Reset cache and render project** is for that: it does one after the other, and
renders nothing if the cache could not be removed. "Render again" on a page never uses the
cache.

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
  found in the `setup` submodule without running it (`source.rkt`). All projects that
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
- Two more things can go, each on its own, and both are remembered. "Focus" dims
  all but the paragraph with the cursor, or all but its line, for those who write a sentence
  per line. "Maximize editing area" takes the side bar and the tabs away. They come in front of the text when the mouse goes to the edge
  of the window, so that nothing moves, and leave with it. A handle at each edge says so.
  It is always there, also while someone types, so it is as quiet as a line. The one at the
  top is never on the page, which can have any colour. Whether the page is shown is a
  separate question, with the same buttons as always.
- Maximizing can fill the whole screen, as a video does. That is a setting, because beside
  another window one wants the other kind. It is on exactly as long as the browser is in full
  screen: Escape and a reload end both, and only a click or a key can bring it back. Where the
  browser allows it, one leaves by holding Escape, which also closes suggestions
  (`ui/fullScreen.ts`).

**The document is the text of the file, always.** Every character of it is there, and
typing changes that character. A page is still a program, with several tags in a line,
so its source is not drawn as a page: it has one size and one typeface. Tags have a
quieter colour, except the one that the cursor is in, and only headings are bold, to find
one's way. We do not edit the rendered page, because a tag can be any function, and
nobody can tell what source would give a changed result.

- A project names its own tags, so a name does not tell what is a heading. `Headings`
  remembers which tags returned one when a document ran. Until a page was shown once, its
  headings look like other text.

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
  others show their cross when pointed at. All are equally wide, and when one is closed the
  next is in its place at once, without gliding there. So one can close many by clicking at
  the same place. They used to be tabs of a folder on a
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
- "Render again" is wherever the output is, beside the text too. There is no button to
  refresh the files: one who looks for a file unfolds the list it should be in, and that
  reads it again.
- What is rarely needed, such as colours, is in Settings and not in the way. The
  server is mentioned only when it is not running, and saving only when it failed.
- Each setting is one row: its name, and at the end what sets it. There is a line between two
  settings, but none before one that says more about the one above, such as what Focus is on.
  When lists had a line of their own below their name, one could not see what belonged together.
- Output files are not in the side bar while their source is there. Nobody edits them.
  What Pollen renders comes first, under "Source files", with pagetrees. The rest, such
  as `pollen.rkt` and templates, is under "Other files".

**The address says what is in front**, so that reloading leads to the same place, and Back
and Forward to the others: `?file=notes/a.html.pm&view=both`, `?screen=tags&tag=pollen.rkt%23link`.

- It is a query and not a path, so the server need not know the places there are.
- A step back leads to another file, tag or screen. How a file is shown, or its new name,
  changes the address without a step. Nor is a page that is rendered again one, which is why
  the preview replaces its page: each new `src` of a frame would be a step.
- Not in it, and gone after a reload: the other open files, undo, and the place in the text.
- Anyone can write an address. A path that leads out of the project is ignored (`routeAt`).

**Show the data, next to what explains it.**

- The Tags screen reads from top to bottom as one asks: what is this tag (its definition), what
  does it do (one use, with its result), and where is it used (a table of all uses).
- The uses are one table, as a list of the calls of a function would be. Each argument has a
  column, whose heading is its name in the definition, and a cell is blank if it was not given.
  "List them by" changes the order of the rows: by which arguments are given, by file, or by
  the values of one argument. So there is one list to learn, and not one for each question.
- No column for what is the same in every use, which a sentence says once, nor for an argument
  that only one use has, which the heading above that use says (`tableOf` in `core/uses.ts`).
- A row does not unfold. It did, with its result and buttons inside, and that broke the columns
  and mixed what is about one use with what is about all. A click on a row picks it instead, and
  the source and result of what is picked are always at the same place, with the same height, so
  the list never moves. There one can also type, to try a change. Nothing else runs: to show what
  each use gives would run each of its pages.
- What is picked stays in sight while the list scrolls: above it, or on a narrow screen below.
- A few rows of each kind are enough to see what a tag is for. "Show all 47 uses" says what one
  gets.
- A value looks like code and how often it occurs like a count (`×12`), or a number next to a
  number cannot be told apart. A blank value is called "empty".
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
- Files and icons glide when something is added to them or removed (`useGlide`), and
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
