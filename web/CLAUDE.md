# Frontend design

How the editor looks, moves, is laid out and is worded: rules, and decisions with their
reasons, including what was tried and given up. As in [the other file](../CLAUDE.md), how
something works is explained next to the code. Do not undo a decision without knowing its
reason, and when one changes, change it here.

It draws on Krug's *Don't Make Me Think*, Tufte's *Envisioning Information*, Saffer's
*Microinteractions* and the writing app [Paper](https://paper.pro/dev).

## Writing comes first

- The editor opens with the text alone. The page is one click away, beside the text or instead
  of it. A tab is always a document, never a place to go: the tags and the server are reached
  from the side bar.
- What is not text goes away. The side bar makes room when a page is shown, and the controls
  fade while someone types. They come back when someone reaches for them, with the mouse where
  they are or with a shortcut, and not whenever the mouse moves.
- Text keeps its lines. Many people wrap theirs by hand, and in a narrower column each of those
  lines breaks twice. So the width is a number of characters and not of pixels. Beside a page
  the column is as wide as alone, and only slides. The page gets the rest, but no less than two
  fifths of the window.
- "Focus" and "Maximize editing area" are independent, and both are remembered. Focus can be on
  a line, for those who write a sentence per line.
- When maximized, the side bar and the tabs come in front of the text, so that nothing moves. A
  handle at each edge says that they are there. It is always visible, so it is as quiet as a
  line, and never on the page, which can have any colour.
- Filling the whole screen is a setting, because beside another window one wants the other kind.
  Only a click or a key can start it, since browsers demand that, so a reload ends it.
- The page goes along with what is written, but only when what changed is out of sight. Moving
  the cursor does not move it, nor does a change to another file, because one may be looking at
  something there.

## The document is the text of the file

Every character of it is there, and typing changes that character. A page is a program, with
several tags in a line, so its source is not drawn as a page: it has one size and one typeface.
Tags have a quieter colour, except the one with the cursor in it, and only headings are bold, to
find one's way.

- A project names its own tags, so a name does not tell what is a heading. We remember which
  tags returned one when a document ran. Until then its headings look like other text.
- The rendered page cannot be edited. A tag can be any function, so nobody can tell what source
  would give a changed result.

What we tried, and why it is gone:

- Drawing the text as on the page and hiding its tags. It is hard to tell whether the next
  letter is still in the style, above all where styles are nested.
- The same, but showing the tags that the cursor is in. The style of a command was read from
  what it made on the page. But a function can put its text anywhere in what it returns, and
  `root` can change it later. So it was right for most tags, wrong for some, and much code.
- Names of tags in the margin. They do not say which of several in a line they mean.

## Nobody should have to think about how the editor works

- One control for one question. The one in use has a cross, and the same click goes back.
- An icon alone only where it is known, or where it is a picture of what it does. Each has a
  tooltip with its name and shortcut.
- Things look like what they are: a folder in the list has an arrow, and files do not.
- What can be clicked looks like it. Commands have a dotted underline, so no text has to
  explain that they open.
- Open documents are names on the same paper as the text. They used to be tabs of a folder on a
  coloured strip, which was easy to understand, but looked like a tool for programmers.
- Tabs are equally wide, and when one is closed the next is in its place at once, without
  gliding there. So many can be closed by clicking at the same place.
- Name things by the user's problem, not by our parts: "A page looks wrong or out of date", not
  "cache management".
- Choosing beats remembering. While someone writes a command, offer the ways and values they
  have used before, not a signature to fill in.
- An error says where it is, and leads there. If nobody can know the place, do not guess one.
- What is rarely needed is in Settings and not in the way. The server is mentioned only when it
  is not running, and saving only when it failed.
- Each setting is one row: its name, and at the end what sets it. There is a line between two,
  but none before one that says more about the one above. When lists had a line of their own
  below their name, one could not see what belonged together.
- There is no button to refresh the files. Who looks for one unfolds the list that it should be
  in, and that reads it again.
- Output files are not in the side bar while their source is there, since nobody edits them.
  What Pollen renders comes before the rest.

**Fonts and sizes.** A font is a list of names, as in CSS. We do not check that they exist,
because browsers do not say: the usual ones come after them. All source text has the editor's
font, also the pieces of it that the interface shows. There is no setting for the size of text,
since browsers have one for each site. So sizes are in `rem`, and never in pixels. Where there is
a touch screen, what one touches is at least 44 pixels high.

## The address says what is in front

Reloading leads to the same place, and Back and Forward to the others. The title of the window
says it too, with what differs first, because the tabs of browsers are narrow.

- It is a query and not a path, so the server need not know which places there are.
- A step back leads to another file, tag or screen. How a file is shown, its new name, or a page
  that was rendered again is not a step.
- Not in it, and gone after a reload: the other open files, and undo.
- Whoever opens the editor without an address is back in the file they were in last, ready to
  write on. That is where they start, and not a step to go back from. That nothing is open has
  an address of its own, so that it stays that way after a reload.
- The browser remembers the place of the cursor in each file, with the words around it. Other
  programs change files too, so if those words are gone, the file opens at its start.
- Anyone can write an address, so it is checked like any input from outside.

## Show the data, next to what explains it

- The Tags screen goes from top to bottom as one asks: what is this tag, what does it do, and
  where is it used.
- All uses are one table, with a column for each argument, in an order that one can choose. So
  there is one list to learn, and not one for each question.
- What is the same in every use is said once in a sentence, and has no column.
- Rows do not unfold. They did, which broke the columns, and mixed what is about one use with
  what is about all. A click picks a row instead, and its source and result are always at the
  same place with the same height, so the list never moves. What is picked stays in sight.
- Only what is picked runs. To show the result of every use would run each of its pages.
- A few rows are enough to see what a tag is for. What shows more says how many: "Show all 47
  uses".
- A value looks like code and how often it occurs like a count (`×12`), or a number next to a
  number cannot be told apart. A blank value is called "empty".
- Offer an action only where it changes something, and say so when a result has nothing to see:
  many projects move `◊title` or `◊tags` from the text to a heading.

**Colour.** Surfaces differ by a little grey, not by borders and boxes, and have no hue: green on
every surface looked like the theme of a desktop. Green is for links and for what one can do.
Yellow means one thing, the command at hand with its result and the value being edited, and is
used for nothing else, or it would mean nothing. What frames the content must not compete with
it: icons and labels are lighter than the text, and there are three sizes of corners.

## Motion shows where something came from, or what changed

Otherwise things stand still.

- What a click does is laid out at once, and only the drawing follows. So nobody waits for a
  movement, and a second click in the middle of one works. What answers a click is quickest,
  what opens is slower, and what goes to another place is slowest, at a third of a second.
- What leaves is gone at once. What stays glides to close the gap, which shows it better.
- Nothing in the text moves while someone types.
- When the page was rendered again, what changed fades in. Not in yellow, since it is not the
  command at hand.
- Only three things move by themselves: the logo while nothing is open, the dot of a file while
  it is saved, and the arrow of "Render again" while a page runs.
- Who asked their system for less motion gets none.

## Offers and hints

An answer is what someone asked for, such as the suggestions after `◊`. It comes at once. An
offer is what nobody asked for, such as to turn something repeated into a tag. Offers must
never cost attention:

- An offer waits for a long pause. A short one may be someone thinking, which is the worst
  moment to interrupt.
- It is a quiet mark in colour, where it applies. It never opens anything, moves anything, or
  takes the focus. Not in yellow, and not by colour alone, which some people do not see.
- Ignoring it is an answer. Whoever goes on writing need not dismiss anything.

A hint that explains the interface is shown a few times and then never again. Nothing that is
only for beginners may stay on the screen for good. We do not teach shortcuts. They are there
for those who look for them, in tooltips and in the search box.

## Doing things for the user

- Never lose what someone wrote or selected. `◊` goes around selected words instead of replacing
  them. Only what we selected ourselves, as an example to overwrite, is replaced.
- What was changed for someone is one step of undo of its own, which gives back what was there.
- Take what to fill in from what the project does in the same directory, before the project as a
  whole. Directories differ: in one blog, posts in one start with `◊title`, in another with
  `◊draft`, and the tag for links has another name in each.
- A new page begins with the tags that more than half of the newest ones in its directory begin
  with. What some of them have is offered. What differs is left blank, for Tab to go through, a
  date is that of today, and what is always the same is there. All of it is shown before the file
  is made, and can be left out.
- The name of a file is asked for, since nobody can guess it. But where the others are named
  after something in them, such as their title, that is asked first and the name follows from it,
  until someone types another one. We tell this by comparing names with what the files say, and
  not by what a tag is called. A title in letters other than A to Z gives no name.

## Put off

- **Saving more often**, so that the page follows sooner. Each save runs the project's code,
  which costs too much. People edit the source here, and the page need not follow each letter.
- **Undoing a deletion, and a history of versions.** Projects are expected to be in git.
- **Changing a number by dragging it.** Hardly any tag in real projects takes a number that one
  would try values of.
