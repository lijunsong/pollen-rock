# Pollen Rock

An editor and server for [Pollen](https://docs.racket-lang.org/pollen/) projects, in your
browser. It shows what your tags do: what each one was given, what it returned, and where that
ended up on the page.

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="pollen-rock/scribblings/images/editor-dark.png">
  <img src="pollen-rock/scribblings/images/editor-light.png" alt="A chapter of Flatland in Pollen Rock. In the source on the left, the command ◊newthought is selected. A card below it says that it was given the text “I call” and gives a span element. On the rendered page on the right, the same words are highlighted.">
</picture>

## Start

With [Racket and Pollen](https://docs.racket-lang.org/pollen/Installation.html) installed (Racket 8.5 or
later):

    raco pkg install pollen-rock
    raco pollen-rock --start-dir <your project>

Then open <http://localhost:8000/editor>.

Only your own machine can connect. With `--public`, everyone on your network can, and there is no
login: they can change your files and run code on your machine.

## What it does

- **Explains a command where it is written.** Put the cursor on a tag to see its arguments, what
  its function returned, and the words it made on the page. Change an argument there, and the text
  follows.
- **Shows every use of a tag.** The Tags screen has its definition, a table of all uses with their
  arguments, and a place to try a change without touching a file.
- **Stays out of the way of writing.** The text comes first, and controls fade while you type. The
  page is one click away, beside the text or instead of it.
- **Knows your project's habits.** A new page can begin with the tags that the others in its
  directory begin with.
- **Works with any Pollen project:** markup, Markdown, preprocessor and poly sources, with your own
  command character. It adds no files of its own to your project.

The REST API at `/rest` is deprecated and will be removed in 0.9. The editor no longer uses it. Until
then, the [documentation](https://docs.racket-lang.org/pollen-rock/) still describes it.

Feedback is welcome in the [issues](https://github.com/lijunsong/pollen-rock/issues).

## Development

The server is written in Racket. In the repository root:

    raco make pollen-rock/main.rkt
    racket pollen-rock/main.rkt --start-dir <a copy of a project>
    raco test pollen-rock    # all its tests

The editor is written in TypeScript, in [web/](web):

    cd web
    npm install
    npx playwright install   # browsers for the tests
    npm run build
    npm run check            # types, lint, unit, integration and browser tests

[AGENTS.md](AGENTS.md) has the rules for working on both, and the decisions behind them.

The pictures show *Flatland* by Edwin A. Abbott, from Joel Dueck's
[try-pollen](https://github.com/otherjoel/try-pollen).

## ChangeLog
### 0.8
Features
 - A new, rewritten editor, which replaces the old one at `/editor`
   - Shows what a command was given, what it returned and where that is on the page
   - A Tags screen with the definition and all uses of each tag, where one can try changes
   - Creates, renames, moves and deletes files, and suggests how a new page begins
   - Renders the project
   - Works on phones and slow connections
 - Documents run in processes of their own, with limits on time and memory
   (`--build-seconds` and `--build-megabytes`)

Deprecated
 - The REST API at `/rest` still works, but the editor no longer uses it, and it will be removed in 0.9

Security
 - The server accepts connections from only this machine unless started with `--public`
 - Requests made by other web sites are rejected
 - Paths can no longer leave the project directory

Bug Fixes
 - Files over 1 MB can be saved

### 0.7.0
Features
 - Server provides mtime on reads and writes of a file to detect modifictions from multiple clients
 - A new design and rewrite of the front end editor. The editor provides a lot of handy features
   - Sidebar for project navigation
   - Multi-client detection to avoid silent overwrite
   - Cursor position tracking in the editor to provide tag path and tag signature
   - Enhanced editor to work better with pollen command boundaries; inserting and deleting braces become smart
   - Editor focus mode to remove UI cluster
   - Resizable vertical and horizontal preview split
   - Syntax highlight for almost all languages (auto detected by file extensions)
 - The editor can highlight and jump to the corresponding position when a piece of searchable text in preview is selected

### 0.6.0
Features
 - Server provides RESTful APIs
 - Docs are available. Yea!

### 0.5.0
Features
 - Support create/rename/delete project files on index page
 - Make editor fonts available locally on the server (network font dependencies are removed)
 - Add server side logging
 - Add `--local` option for secure access

Bug Fixes
 - fixed a bug that could cause data lose when user closes browser immediately after typing.
 - fixed a bug that TAB replaces select region with a TAB; TAB now indents a selected region

### 0.4.1
Features

 - Editor can edit Racket and HTML files
 - Editor recognizes Racket code in Pollen file (supports mixed pollen and Racket code in pm files)

Enhancement

 - Editor parser respects the command char defined in pollen.rkt and pollen/setup.


### 0.4.0
Features

 - Implement a simple autocomplete that can autocomplete tag names defined and exported in pollen.rkt

Enhancement

 - Editor now shows server errors
 - UI supports updating editor settings
 - CodeMirror upgrades to 5.27
 - Implement JSON RPC in racket to provide a manageable way to extend server features
 - Completely rewrite the editor using ES6; implement the editor in event-based MVC

Break Compatibility

 - Removed shell command panel (keep the app simple; not sure how useful it is to others)

### 0.3.2

Features

 - add theme (rename Help to Settings)

Enhancement

 - upgrade CodeMirror to 5.24

### 0.3.1

Features

 - add option (--no-shell) to disable the terminal
 - add checks on unsaved document before browser is closed

### 0.3.0

Features

 - add protocol to watch file changes
 - Implement auto-reload rendered pages

### 0.2.0

Features

- add the ability to run shell command in editor
- add a placeholder in editor for an empty article body
- add buttons "shell" and "help"

Enhancement and Bugfix

- Improve autosave: it takes place only when users stop typing
- Improve Preview: Preview rendering interacts nicely with autosave.
- Redefine layout to remove two adjacent scrollbars on Windows
- Redefine layout to display a clean layout on mobile
- Improve scrolling: scolling in Preview doesn't affect other
  components now.
