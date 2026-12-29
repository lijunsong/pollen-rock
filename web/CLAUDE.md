# Frontend design

How the editor looks, moves, is laid out and is worded: rules, and decisions with their
reasons, including what was tried and given up. As in [the other file](../CLAUDE.md), how
something works is explained next to the code. Do not undo a decision without knowing its
reason, and when one changes, change it here.

It draws on Krug's *Don't Make Me Think*, Norman's *The Design of Everyday Things*, Tufte's
*Envisioning Information*, Saffer's *Microinteractions*, Butterick's
[Practical Typography](https://practicaltypography.com) and the writing app
[Paper](https://paper.pro/dev).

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
- Say what we found, and not what is so, where we cannot know: "No tag function found", since a
  package can have one.
- What is rarely needed is in Settings and not in the way. The server is mentioned only when it
  is not running, and saving only when it failed.
- Each setting is one row: its name, and at the end what sets it. There is a line between two,
  but none before one that says more about the one above. When lists had a line of their own
  below their name, one could not see what belonged together. A heading names what a setting is
  about where its name alone does not tell.
- There is no button to refresh the files. Who looks for one unfolds the list that it should be
  in, and that reads it again.
- Output files are not in the side bar while their source is there, since nobody edits them.
  What Pollen renders comes before the rest.

**Windows and forms.** People see groups before they read words, so what belongs together stands
together, and what does not stands apart.

- Before drawing one, sort all that it says into what someone must decide, what they may change,
  and what follows from that. Each is a group with a place of its own. What all else depends on is
  where one starts to read, what must be decided comes next, with its result right below it, and
  what may be changed is last.
- What may be ignored looks like it: on a quieter surface, and it says that it is optional and where
  it comes from. Otherwise people stop at a value they did not write and wonder if it is right.
- Ask for each thing once. Two fields of which one follows from the other are one field, with what
  follows shown as a result. What can be changed as easily later, in the text, needs no control:
  show it, and offer to leave out all of it.
- To add something, lay out the whole window anew. One more row for each new thing is how the
  window for a new file came to have a title, a name and a box to tick for each tag, and nobody
  could tell how they belonged together.
- Then look at a picture of it, with the most and the least that it can have in it, and count the
  things that ask for attention. Take away until each has a reason.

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
it: icons and labels are lighter than the text.

## Typography

Type is there to be read, and here for hours by the person who writes. So the text being written
comes first: its size, the space between its lines and their length are chosen for it, and
the rest of the interface follows and stays quieter.

- **A difference must mean something.** Each size, weight and colour of text says what kind of
  thing it is, so there are few of them, and what is alike looks alike. There were eight sizes and five
  weights. Nobody saw what the differences meant, and the largest titles were louder than the text.
- **Emphasis is contrast.** When all rows of a list are bold, none stands out. Use the smallest
  difference that one can see: space first, then colour, then weight, then size.
- **What is meant to be read can be read.** A sentence that explains something is never in the smallest
  size. If it seems to need that, it is too long or not needed.
- **Numbers from a book are where to start**, and writing with them for a while decides. Change them for
  everything at once, in one place, and not where something looks wrong.

What follows from that:

- **Sizes.** There are five, at the top of `styles.css`: for the name of a screen, for that of a window or a
  part of a screen, for the text being written and nothing else, for what the interface says, and for lists,
  labels and code. They are in `rem`, and never in pixels, since browsers have a setting for the size of text
  for each site. So we have none.
- **Lines** are 155 percent of the size of the text apart, everywhere (`--leading`). At 175, as it was
  for the text being written, fewer lines were in sight, and the lines of a paragraph fell apart. Butterick gives 120
  to 145, but 145 felt tight to write in.
- **Semibold** is for headings, the names of fields and choices, and buttons that stand by themselves, and regular
  for the rest, also for what is chosen: that has a surface already.
- **Numbers** in a column are aligned at the right, with digits of the same width and a comma in thousands,
  so that one sees which is larger without reading them.
- **Fonts.** A font is a list of names, as in CSS. We do not check that they exist, because browsers do
  not say: the usual ones come after them. All source text has the editor's font, also the pieces of it that
  the interface shows. Its letters have one width, because it is code too, although Butterick advises against
  such fonts.
- **Links** are underlined, against his advice too, since not everybody sees their colour. Only the names
  of files in a table, where all of a column are links, have the line just when the mouse is on them.

**Icons** are drawn alike, in `icons.tsx`. Characters such as `×` and `⋯` are no icons, since each
font draws them in another way. The nib of a pen is the picture of a project, and the same drawing as
in the logo. It used to be a yellow lozenge, but yellow is for the command at hand, and a lozenge means
tags.

## Space, edges and surfaces

People see what is near each other as one thing before they read a word of it. So space is what
groups, and a surface, a line or a box is added only where space cannot do it.
`src/ui/styles.test.ts` checks what a program can see of this and of the sizes of text.

**Space** is one of these, and nothing between, because two distances that are almost the same look
like a mistake, and nobody can see what they mean:

| Pixels | Between |
|---|---|
| 4 | what is read as one: a label and its field, a name and what is said about it, buttons that are alternatives |
| 8 | the parts of one thing: an icon and its word, a row's text and the row's upper and lower edge (in long lists, whatever the height of a row leaves) |
| 12 | the text and the sides of what can be clicked (8 in the side bar, which is narrow) |
| 16 | the things in a group, and the text and the edge of a surface |
| 24 | groups, and what is in a window and its edge |
| 40 | the parts of a page, and a page and its edge (16 on a phone) |
| 64 | the end of a page and the end of what scrolls |

- To set things apart, take the next larger one. If all are apart, none are: make what is in the
  groups closer instead.
- What is above a heading is more than what is below it, since it belongs to what follows.
- **Each screen and window has one left edge**, for headings, text, fields and rows. A surface
  behind some of it, such as the chosen row, reaches out beyond that edge, so that the text in it stays
  in line with the rest. In a window that is 12, and on a page 16.
- Numbers and what one does to a row are at the right edge, which is one line too.

**Lines and edges.** A line (`--line`) separates two things where space is not enough, as between
settings that have one or two lines each, and is faint. The rows of a table have space and no lines. An edge
(`--edge`) goes around what one can type in or choose from, or a button beside a more important one, and
has a contrast of about 3 to 1, since it says where one can do something. Fields used to have the
colour of lines, and one field another colour than the rest.

- No edge where the surface says it already: the fields in the yellow card and the search boxes at
  the top of a list.
- Nothing else has a box. The kinds of a new file were eight boxes, and the loudest part of the
  window. They are choices, so now they look like that: a round button before each.

**What can be used looks the same everywhere.**

- It has one of three heights: `--alone` where it stands by itself (a field, the main button, an icon),
  `--grouped` in a row or a group of a few (a tab, a choice), and `--listed` in a long list. On a touch
  screen all three are 44 pixels, so a new control need not think of that.
  What has one line of text has that height by itself, and not from space above and below the text, or
  it would change with the space between lines.
- Corners have three sizes: small in rows and lists, middle for what stands by itself and for
  windows, large for what holds a page. In a surface, corners are not larger than its own.
- What the mouse is on has one tint (`--hover`), and what is chosen another (`--pick`).
- A window or a screen has one main button, in a window at its end. **What cannot be undone is red**,
  and named by what it does: "Delete", not "OK". It must not look like the button that one clicks
  all day.

**Shadows** say how far something is above the desk: the page lies on it, what opens floats for
a moment, and a window stops everything else. There is one for each.

Do not repeat in a row what its name says. The search box shows the folder of a file, and nothing for
one that is in none.

To judge a change, take pictures of all screens, wide and as on a phone, in light and dark, and
compare them with those from before. A number that looks right in one place is often wrong beside
another.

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
- A new page is what most of the others in its directory are, such as Markdown or a poly source. It
  begins with the tags that more than half of the newest ones begin with, up to an empty line: what
  comes after that is text. What differs is left blank, for Tab to go through, a date is that of
  today, a number that of the file is the next one, and what is always the same is there. What only
  some have is not offered, since choosing takes longer than typing it.
- The name of a file is asked for, since nobody can guess it. But if the others start with a day or
  are numbered without large gaps, so does it. And if they are named after something in them, such
  as their title, one types that and the name follows. We tell this by comparing names with what the
  files say, and not by what a tag is called. What has hyphens and neither
  spaces nor capitals is a file name.
- The window for a new file has the folder in its top right corner, on which all else depends, then
  what to make, a name with what that makes, and apart from those the beginning that is suggested.
  One click leaves it out for this file, and a setting with the same words for all. What the file is
  and how it is named still follow the others.

## Put off

- **Saving more often**, so that the page follows sooner. Each save runs the project's code,
  which costs too much. People edit the source here, and the page need not follow each letter.
- **Undoing a deletion, and a history of versions.** Projects are expected to be in git.
- **Changing a number by dragging it.** Hardly any tag in real projects takes a number that one
  would try values of.
