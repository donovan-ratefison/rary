# rary

rary is a node canvas framework for Emacs 32. A board shows nodes and
edges that you can move, link, resize and zoom. The scene, the
interactions and the undo are in Emacs Lisp. A Rust module draws the
board with Cairo and Pango into the canvas image of Emacs 32. Org and
Markdown are first-class node content: a node can own its text or show
an Org heading or a file, and it follows the changes of its source.

Status: experimental. rary works only with development builds of
Emacs 32.

![rary draws the call graph of its own source code (make showcase)](docs/showcase.png)

![A board with 500 cards](docs/demo.png)

![Org and Markdown nodes](docs/text-demo.png)

## Requirements

- Emacs 32 with canvas support: the image type `canvas` and the
  function `canvas-refresh`. Emacs master after commit `c9f0656d47`
  (2026-11-21) shows a black canvas on Cairo builds. Commit `0f36c10`
  works.
- A Rust toolchain with cargo, Rust 1.92 or later
  (<https://rustup.rs>).
- A C linker, pkg-config and the development files of Cairo, Pango and
  GLib. On Debian: `build-essential pkg-config libcairo2-dev
  libpango1.0-dev`. The build does not need libclang.

## Install

With `package-vc-install`:

```elisp
(package-vc-install "https://github.com/donovan-ratefison/rary")
```

Then build the module with `M-x rary-build-module`. The command runs
`cargo build --release` in the package directory, shows the output in
a compilation buffer, then copies the library to `rary-core.so` and
loads it. Before the module is built, rary loads, but a board signals
an error that tells you to run `M-x rary-build-module`.

The manual way:

```sh
git clone https://github.com/donovan-ratefison/rary
cd rary
make build
```

```elisp
(add-to-list 'load-path "/path/to/rary")
(require 'rary-text)   ; Org and Markdown nodes
(require 'rary-file)   ; .rary board files
```

Only GNU/Linux was tested. On macOS, `rary-build-module` copies the
`.dylib` library to the name that `module-file-suffix` gives.

## Quick start

- `M-x rary-showcase`: a film of about 50 seconds in which rary draws
  the call graph of its own source code. See [Showcase](#showcase).
- `M-x rary-demo`: a board with 500 cards and their edges.
- `M-x rary-text-demo`: Org and Markdown nodes, two of them show
  temporary source files.
- `C-x C-f notes.rary`: open a board file, or make a new empty board.
  Add a node with `n`, save with `C-x C-s`.

## Keys and mouse

On a board:

| Key or mouse | Action |
|---|---|
| Click | Select the node or edge under the pointer. On the background, clear the selection. |
| Shift+click | Add the node or edge to the selection, or remove it. |
| Click a selected node | Run `rary-node-click-functions` (follow a link in an Org or Markdown node). |
| Drag a node | Move the selected nodes. |
| Drag the port (right side of a selected node) to a node | Add an edge. |
| Drag the handle (bottom right corner of a selected node) | Resize the node. |
| Drag the background, or drag with the middle button | Pan. |
| Shift+drag the background | Select the nodes in a frame. |
| Double click | On a node, activate it. On the background, add a node. |
| Right click | Open the context menu of the node, edge or background under the pointer. |
| Wheel | Zoom at the pointer. |
| Click or drag in the minimap | Center the view on that point, move the view. |
| `RET` | Activate the selected node (open its editor), or edit the label of the selected edge. |
| `<menu>`, `S-<f10>` | Open the context menu of the selection. |
| `M-w`, `C-w`, `C-y` | Copy, cut, paste the selected nodes (also between two boards). |
| `d` | Duplicate the selected nodes. |
| `c` | Set the color of the selected nodes. |
| `r` | Rename the selected node. |
| `o` | Open the editor of the selected node in a side window. |
| `n` | Add a node at the center of the view. |
| `l` | Add an edge from the first to the second selected node. |
| `e` | Edit the label of the selected edge. |
| `DEL`, `<delete>` | Delete the selected nodes and edges, after a confirmation. |
| `TAB`, `S-TAB` | Select the next or the previous node. |
| `M-<arrow>` | Select the nearest node in that direction. |
| `S-<arrow>` | Move the selected nodes by 10 units. |
| `<arrow>` | Pan. |
| `+`, `=`, `-` | Zoom in, zoom out. |
| `f` | Show all nodes. |
| `0` | Show the origin at zoom 1. |
| `m` | Show or hide the minimap. |
| `L` | Lay out the nodes (the selected nodes when two or more are selected). |
| `C-x h` | Select all nodes. |
| `C-g`, `<escape>` | Clear the selection. |
| `C-/`, `C-_`, `C-x u` | Undo. |
| `C-?`, `C-M-_` | Redo. |
| `C-c C-o` | Follow a link of the selected node. |
| `C-c C-f` | Fit the height of the selected nodes to their text. |
| `C-c C-j` | Show the source of the selected node. |
| `g` | Read all the sources of the board again. |
| `q` | Bury the board buffer. |
| `C-x C-s`, `C-x C-w`, `M-x revert-buffer` | Save, save as, read again (board files). |

The keys `o`, `C-c C-o`, `C-c C-f`, `C-c C-j` and `g` come from `rary-text`.

The mouse pointer shows what a press does at its place:

| Under the pointer | Pointer |
|---|---|
| A node (body, port, link in the text, frame border), an edge, the minimap | Hand |
| The resize handle of a selected node | Left-right arrow |
| The background | Arrow |

During a pan the pointer is a hand, during a resize it stays a
left-right arrow. Emacs has only a small set of pointer shapes for
text and images (`arrow`, `hand`, `hdrag`, `nhdrag`, `text`,
`hourglass`), so there is no diagonal arrow and no crosshair. A board
changes the `pointer` property of its canvas character from a
`help-echo` function: a mouse movement runs no command, does not draw
the board and does not clear the echo area.

In the editor of a node:

| Key | Action |
|---|---|
| `C-c C-c` | Save the text and close the editor. In an Org editor, on a check box, in a table, on a heading with tags, or on a `#+BEGIN_SRC`, `#+CALL` or `#+TBLFM` line, run the Org action of `C-c C-c` instead. On other `#+` lines, Org would restart its mode and turn off the editor, so `C-c C-c` saves there. |
| `C-c C-k` | Close the editor without a save. |
| `C-x C-s` | Save the text. The editor stays open. |
| `C-c C-d` | Move the editor to its next place: child frame, side window at the right, side window at the bottom, child frame again. The text, the undo history and point stay. The next editors of the session open at that place. |

`M-x rary-text-edit-to-side`, `rary-text-edit-to-bottom` and
`rary-text-edit-to-frame` move the editor to one place.

The editor child frame has the size of the node on the screen, at
least 520 x 320 pixels (option `rary-text-edit-min-size`), and it
stays in the frame of the board. Its header line has the buttons
Save (save and close, also on an Org check box), Cancel (it asks before
it drops changed text) and Move, then the node title. The Move button
names its next place with an icon: To right, To bottom, To float. The tooltip of each button shows its
key. Drag the title part of the header line to move the child frame,
drag its border to resize it. A press on the board outside a child frame editor saves
and closes the editor, as in other canvas applications. A side window
editor stays open: drag its divider to make it larger.

## Context menu and clipboard

A right click opens a menu for the element under the pointer. A right
click on a node that is not selected selects only that node. A right
click on a node of a multi-selection keeps the selection: the items
act on all selected nodes. The menu key and `S-<f10>` open the same
menu for the selection, at the selected node.

- Node: Edit, Edit in side window, Edit at the bottom, Rename..., Color, Copy, Cut,
  Duplicate, Delete, Bring to front, Fit height to text. A node with a
  source adds Visit source and Detach from source. A click on a link
  adds Follow link.
- Edge: Edit label..., Kind (Arrow, Line, Dashed, Flow), Delete.
- Background: New node here, Paste here, Paste text as node, Add Org
  heading here..., Add file here..., Select all, Fit view, Lay out,
  Minimap (a toggle), Undo, Redo.

The colors come from the option `rary-colors`. `c` asks for a color
name, "Default" (the theme color) or "Custom..." (any Emacs color).

`M-w` copies the selected nodes and the edges between them. The copy
is for all boards. It also puts the titles and texts in the kill ring,
so `C-y` in another buffer pastes the text. `C-y` on a board pastes
the nodes with new IDs, 24 units further at each paste. Paste here
puts the group at the pointer. Paste text as node makes an Org node
from the last kill. A copy of a node with a source shows the same
source and follows its changes.

`r` renames a node. The title of a node with a source comes from the
source: rename the heading in the source, or detach the node first.

A client package adds menu items with the hook
`rary-context-menu-functions`. Each function gets the menu (a keymap),
the hit (`(node ID PART)`, `(edge ID)` or nil) and the world point, and
returns the menu:

```elisp
(defun my-board-menu (menu hit _x _y)
  "Add a Link item to the node MENU of HIT."
  (when (eq (car hit) 'node)
    (define-key-after menu [my-link] '(menu-item "Link the two nodes" rary-link)))
  menu)
(add-hook 'rary-context-menu-functions #'my-board-menu)
```

## Animation

The edge kind `flow` is an arrow on a faint track with dashes that
move from the source to the target. Use it to show a direction of
work, for example the steps of a process.

The view moves with an ease-in-out motion of 0.25 seconds for `f`,
`0`, `+`, `-` and the keyboard navigation. The wheel and the pan stay
immediate. New nodes (`n`, paste, duplicate) fade in.

Each board has one animation clock. It runs only while a window shows
the board and the board has a flow edge or a running animation. A
buried board or a board with nothing to animate has no timer.

Any input stops a view animation or a layout where it is. Set the
option `rary-animate` to nil to turn all animations off: then each
animated change jumps to its end state at once (for accessibility or
slow machines).

## Minimap

`m` shows or hides the minimap in the bottom right corner. It shows
all nodes in their colors and the visible part of the board. A press
in the minimap centers the view on that point, and a drag moves the
view. The minimap is not an undo step and is not saved in the board
file. Set the option `rary-minimap` to t to show it on new boards.

## Auto layout

`L` (`M-x rary-layout`) places the nodes with a force-directed
layout: the nodes push each other away with their sizes, the edges
pull their nodes together, and a light gravity pulls the nodes to the
center of their start box. The nodes glide to their place in about
two seconds, then the layout stops. At the end, no two cards overlap.

- With two or more selected nodes, only the selected nodes move. The
  other nodes stay in place and push the moving nodes away.
- Frames do not take part.
- The whole layout is one undo step. `C-/` puts all nodes back.
- Any input stops the layout and keeps the current positions.

The layout compares each pair of nodes, so its cost grows with the
square of the node count. With 150 nodes, one step takes about 5 ms
when `rary.el` is byte-compiled.

## Showcase

`M-x rary-showcase` (or `make showcase`) plays a film of about 50
seconds. You only look:

1. A title card fades in on an empty board.
2. rary reads its own source files with `read` (it never evaluates
   them). The graph grows from the center: one node for each
   function, colored by file, with the first line of its docstring,
   and one edge for each call. The layout runs while the graph grows.
3. The camera shows the whole graph and the minimap turns on.
4. The camera walks along a call chain: each edge of the chain becomes
   a flow edge, and the camera glides to the next function at a zoom
   where you can read the cards.
5. The board follows a dark theme (`modus-vivendi`) and comes back to
   the themes of the session.
6. The camera shows the whole graph again and a card with hints fades
   in. Then the board is a normal board.

Any key or mouse press stops the film at once and leaves a normal
board. The film is a list of timed steps: Emacs stays free during the
film. `make showcase` byte-compiles `rary.el` and `rary-showcase.el`
on each run, starts Emacs with the theme `modus-operandi`, and deletes
the `.elc` files when Emacs exits.

## Org and Markdown

Load `rary-text` to get the node formats `org` and `markdown`. A
board also loads it when it first shows a node in one of these
formats.

- New nodes have the format of the option `rary-default-format`:
  `org` by default. This is true for `n`, a double click on the
  background, Paste text as node and `rary-demo`. Their editor is in
  Org mode. A `plain` node opens in Text mode. `rary-add-node` from
  Lisp still makes a `plain` node when it gets no `:format`.

- A node can own its text. `RET` or a double click opens the text in
  an editor over the node, in Org mode, or in Markdown mode when it is
  installed. `o` opens the editor in a side window at the right of the
  frame. Set `rary-text-edit-display` to `side-window` to use it for
  all nodes, to `bottom-window` for a side window at the bottom, or to
  `window` for a normal window. `C-c C-d` in the editor changes the
  place for the session.
- A node can show an Org heading (`M-x rary-text-add-org-heading`, or
  `M-x rary-text-send-heading-to-board` in an Org buffer) or a whole
  file (`M-x rary-text-add-file`). The source stays the source of
  truth. The node text is a cache. The heading gets an ID when it has
  none.
- Live sync: 0.4 seconds after a change in a live source buffer, the
  node shows the new text. `g` reads all the sources again. A node
  whose source is missing keeps its text and shows "Source missing".
  `M-x rary-text-detach` makes the node own its text.
- The editor of a referenced node is the source buffer, narrowed to
  the heading. A save writes the source file.
- `rary-text-edit-entry` opens the same editor on any Org heading, from
  a marker, without an ID and without a node. Cancel keeps the changes
  in the Org buffer, unsaved.
- Links are clickable: web and mail links open in the browser, file
  links and paths open the file, Org `id:` links go to the heading,
  internal links search the source of the node. Other link types are
  refused, they never run.
- Shown: headings with TODO keywords and tags, bold, italic,
  underline, strike, code and verbatim, lists with check boxes, links,
  source and example blocks, fixed-width lines, quotes, tables,
  horizontal rules. Hidden: comments, keywords, drawers, planning
  lines.

Not supported: inline images (an image link shows as a link), LaTeX,
footnotes, Markdown reference links, setext headings and raw HTML
(shown as text), emphasis across two lines. The line breaks of the
source stay: a paragraph is not filled again.

## Use as a framework

This example makes a board with the public API, adds two nodes and
an edge, reacts to the changes and to the activation of a node, and
registers a custom format:

```elisp
;;; my-board.el --- A small rary client  -*- lexical-binding: t; -*-
(require 'rary)

(defun my-board-bold (node)
  "Return the text of NODE in bold, as Pango markup."
  (concat "<b>" (rary-format-plain node) "</b>"))

(add-to-list 'rary-format-functions '(bold . my-board-bold))

(defun my-board ()
  "Show a board with two nodes and one edge, and return its buffer."
  (interactive)
  (let ((buf (rary-board-create "*my board*")))
    (with-current-buffer buf
      (let ((a (rary-add-node :x 40 :y 40 :title "Plain" :text "A <plain> body."))
            (b (rary-add-node :x 360 :y 100 :title "Bold" :text "A bold body."
                              :format 'bold :color #xfef3c7)))
        (rary-add-edge a b :label "next"))
      (add-hook 'rary-change-functions
                (lambda (op type id) (message "%s %s %s" op type id))
                nil t)
      (add-hook 'rary-node-activate-functions
                (lambda (id) (message "Open %s" (rary-node-title (rary-node id))))
                nil t))
    (pop-to-buffer-same-window buf)
    buf))
```

The functions work on the board in the current buffer. A node is a
`rary-node` struct with the slots `id x y w h title text format kind
color image tint flip data`, an edge is a `rary-edge` struct with the
slots `id from to label kind data`. The node kinds are `card`, `text`,
`frame`, `image` and `caption`. A node of kind `image` draws the SVG or
PNG file of its `image` slot (an absolute file name), filled with the
color `tint` when it is not nil, mirrored when `flip` is non-nil, with
its title below. `rary-set-image-label-style` shows this title as a pill
(default) or as plain semibold text with a color, an outline and a size.
A node of kind `caption` shows only its text, centered in its box,
in its `color`: the pointer, the selection, the keyboard navigation,
the layout and the minimap skip it. The edge kinds are `arrow`, `line`, `dashed` and `flow`.
The `data` slot is a free plist for your application.

`rary-set-backdrop` draws world rectangles with vertical gradients
below the scene, `rary-set-decor` draws shapes (rectangles, ellipses,
polygons, lines) with plain, linear or radial fills below the nodes or
above them, with a parallax, and `rary-set-hud` draws texts at fixed
places on the canvas, with the outline of `rary-set-hud-style`.
`rary-clear` keeps them. `rary-set-text-min-px` sets the screen size
under which text shows as bars (7 logical pixels by default).
`rary-refresh-theme` sends the theme of `rary-theme-function` again,
for example after a mode sets a buffer-local theme function. `rary-show-popover`
shows a card with a title, a subtitle and icon buttons above a node;
a click on a button runs `rary-popover-functions`. A selected node of
kind `image` has a halo on the ground in place of the border and the
handles. `rary-hover-functions` gets the
element under the pointer each time it changes, and
`rary-drop-functions` gets the moved node IDs at the end of a drag.

| Group | Functions and variables |
|---|---|
| Board | `(rary-board-create &optional NAME)`, `(rary-clear)`, `(rary-redraw)`, `rary-mode` |
| Nodes | `(rary-add-node &rest PLIST)`, `(rary-update-node ID &rest PLIST)`, `(rary-move-node ID X Y)`, `(rary-raise-node ID)`, `(rary-delete-node ID)`, `(rary-node ID)`, `(rary-nodes)`, `(rary-node-edges NODE-ID)`, `(rary-node-fit-height ID)`, `(rary-new-node &optional X Y)` |
| Edges | `(rary-add-edge FROM TO &rest PLIST)`, `(rary-update-edge ID &rest PLIST)`, `(rary-delete-edge ID)`, `(rary-edge ID)`, `(rary-edges)` |
| Selection | `(rary-select NODE-IDS &optional EDGE-IDS)`, `(rary-selected-nodes)`, `(rary-selected-edges)` |
| Clipboard and menu | `(rary-copy)`, `(rary-cut)`, `(rary-paste &optional X Y)`, `(rary-duplicate)`, `(rary-paste-text &optional X Y)`, `(rary-set-color COLOR)`, `(rary-rename ID TITLE)`, `(rary-context-menu HIT X Y)`, `rary-context-menu-functions`, `rary-rename-functions`, `rary-colors` |
| View | `(rary-view)`, `(rary-set-view X Y ZOOM)`, `(rary-animate-view X Y ZOOM &optional SECONDS)`, `(rary-fit-view)`, `(rary-reveal-node ID)`, `(rary-toggle-minimap)`, `(rary-pixel-to-world PX PY)`, `(rary-hit PX PY)`, `rary-minimap` |
| Backdrop, decor and HUD | `(rary-set-backdrop RECTS)`, `(rary-set-decor ITEMS)`, `(rary-set-hud ITEMS)`, `(rary-set-hud-style OUTLINE WIDTH)` |
| Text look | `(rary-set-image-label-style &rest PLIST)`, `(rary-set-text-min-px PX)`, `(rary-refresh-theme)` |
| Popover | `(rary-show-popover ID TITLE SUBTITLE ACCENT BUTTONS)`, `(rary-hide-popover)`, `(rary-popover)`, `rary-popover-functions` |
| Pointer | `rary-hover-functions`, `(rary-hovered)`, `rary-drop-functions` |
| Animation and layout | `(rary-fade-node ID FROM TO &optional SECONDS)`, `(rary-run-animation KEY FN)`, `(rary-stop-animation KEY &optional FINISH)`, `(rary-layout &optional NODE-IDS)`, `rary-animate` |
| Undo | `(rary-undo)`, `(rary-redo)`, `(rary-undo-group &rest BODY)`, `rary-inhibit-undo`, `rary-undo-limit` |
| Hooks and options | `rary-change-functions`, `rary-selection-changed-hook`, `rary-node-activate-functions`, `rary-node-click-functions`, `rary-format-functions`, `(rary-format-plain NODE)`, `rary-new-node-function`, `rary-theme-function`, `(rary-theme)` |
| Files | `(rary-file-write FILE)`, `(rary-file-read FILE)`, `rary-file-after-load-hook`, `rary-file-mode` |
| Org and Markdown | `(rary-text-add-ref-node TYPE REF &rest PLIST)`, `(rary-text-org-to-markup STRING)`, `(rary-text-markdown-to-markup STRING)`, `(rary-text-links STRING FORMAT)`, `(rary-text-follow TARGET &optional NODE)`, `(rary-text-edit ID &optional DISPLAY)`, `(rary-text-edit-entry MARKER &optional DISPLAY TITLE NODE-ID)`, `rary-text-edit-closed-functions`, `(rary-text-refresh)` |

## File format

A board file has the extension `.rary`. It is JSON with one node or
one edge on each line, so that a diff shows the changed nodes:

```json
{"rary": 1,
 "view": {"x":0.0,"y":0.0,"zoom":1.0},
 "nodes": [
  {"id":"n1","x":300,"y":260,"w":220,"h":110,"title":"New node"},
  {"id":"api","x":40,"y":40,"w":240,"h":120,"title":"From the API","text":"Added with *rary-add-node*.","format":"org","color":14482663}],
 "edges": [
  {"id":"e2","from":"n1","to":"api"}]}
```

- `rary` is the format version. rary refuses a file with a higher
  version and does not change it.
- The nodes are in z-order: the top node is the last.
- A key with its default value is not written: `format` `plain`,
  `kind` `card` or `arrow`, no `color`, an empty `label`, empty `data`.
- `data` is the plist of the node or edge as a JSON object. Its values
  can be strings, numbers, `t`, plists with keyword keys, and lists or
  vectors of these. A list whose first element is a keyword is a
  plist. A key with the value nil is not written. An array comes back
  as a list. Another value stops the save with an error that names the
  node and the key.
- `C-x C-s` writes a temporary file and renames it, so a file is never
  partly written. The first save makes a backup file as for a normal
  file. Auto-save is off for board buffers: the buffer text is only the
  canvas.
- When a file cannot be read as a board, `find-file` shows it as JSON
  text with the error message.

## Development

- `make build`: build the module and copy it to `rary-core.so`.
- `make test`: build, then run the Rust tests and the ERT tests.
- `make demo`: build, then start Emacs with `rary-demo`.
- `make showcase`: build, then play the film of `rary-showcase`.
- `make bench`: build, then measure pan, zoom and drag in Emacs.
- `make bench-render`: measure the drawing without Emacs.

The Makefile uses `EMACS`, set it to your Emacs 32 binary. The
contract between Emacs Lisp and the module is in
[docs/module-api.md](docs/module-api.md).

## Known limits

- The zoom range is 0.1 to 4.0 for all boards.
- A copied node keeps its source file name as it is. A relative name
  is relative to the board directory: a paste into a board in another
  directory shows "Source missing".
- No scroll in a node: the text that does not fit is cut. `C-c C-f`
  fits the height of a node to its text.
- No inline images in nodes.
- The selection is not saved in the board file. A relative source
  file name stays relative to the board directory: `C-x C-w` to another
  directory does not change it.
- The Org and Markdown conversion cache drops all its entries at 2000.
- The module finds an edge by a linear search when it adds or removes
  one. Boards with very many edges get slower edits.
- Only GNU/Linux was tested.
- At 1915 x 990 pixels, a frame with about 150 visible nodes takes
  about 20 ms to draw and show (the module draw and the canvas
  refresh), so the layout and the camera moves run at 45 to 55 frames
  per second on the test machine, not 60.

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
