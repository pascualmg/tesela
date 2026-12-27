# Working on tesela

What tesela does and how to use it is in `README.md`. This is how to change it, for
people and for programs that write code.

## Rules

1. **English everywhere**: names, docstrings, comments, tests and commit messages.
2. **A piece asks for roles, never for a colour**, and it does not look at the
   window, the frame or the buffer: the same data draws the same bytes in batch, in
   a window and on a web page. Only `tesela-grid` and what paints touch a buffer.
3. **What is not known is drawn as not known**: nil is a «?» in `faint`, never a zero
   and never in the colour of what is well, in SVG and in text.
4. **What comes from outside is escaped**, with `tesela-honeycomb-escape` or by
   `svg.el`. The escape never signals, whatever it is given.
5. **What can be pressed is said once**: the zones of a region are those of its SVG
   (`data-id`, `data-action`) and those of the image. The name of a hot spot is a
   string: Emacs takes a symbol for the prefix of a key and the click is lost.
6. **A rule enters with its test and its mutation.** See the test fail first; then
   add to `test/mutations/*.txt` an expression that breaks the rule, and see the test
   notice it.
7. **The examples of the README are only in the README.** The tests, the screen check
   and the pictures take them from there; after changing one, `make pictures`.
8. **All the data is invented**, in tests, examples and pictures.

## Commands

| Command | What it does |
|---|---|
| `make check` | compiles with every warning an error, and runs the tests |
| `make mutate` | breaks each rule in turn and says which ones no test noticed |
| `make gui` | runs the examples in a graphical Emacs in a virtual screen and presses them (Xvfb, xdotool) |
| `make pictures` | draws the images of the README again (Xvfb, scrot) |

`EMACS=` picks the Emacs. Run `make check` in one built without a window system too
(`emacs-nox`): that is what the CI has, and some functions are not there. `make guard`, part of `make check`, looks for the words of a
list that you may keep outside the repository, one on each line, and is skipped
without it.

## Map

| File | What it owns |
|---|---|
| `tesela.el` | the tree of a card, its two outputs, the cache of images and the grid |
| `tesela-honeycomb.el` | the pieces of a board: strings of SVG and regions, the width of a text, and turning a region into an image; it does not need `tesela.el` |
| `tesela-kpi.el` | what an indicator says, its formats, the board, and their twins in text |
| `doc/` | the pictures, what draws them, and `shop.el`, the board of the README |
| `test/` | a file for each source, one for the README, `gui`, `mutate` and the mutations |

## Done on purpose

- **Images are built by hand**, as a list, and not with `create-image`: with a `:map` it
  draws the image once more to measure it and keeps that copy, megabytes at a time.
- **The same card gives back the same image object**: Emacs keeps a copy for each
  object it has drawn, and repainting would pile them up.
- **The width of a text is an estimate, and by excess**: there is no font to ask, in
  batch or in a browser. It is that of the widest font of the list, letter by letter.
- **An unknown role of the honeycomb is drawn in magenta**: in black, on a dark board,
  nobody saw it.
