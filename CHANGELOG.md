# Changelog

All notable changes to this project are in this file. The format is
based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## [0.1.0] - Unreleased

### Added

- Boards in `rary-mode`, drawn by the Rust module `rary-core` with Cairo and Pango into the Emacs 32 canvas image.
- Nodes and edges with string IDs, a selection and a view, with a public Lisp API.
- Hooks for model changes, selection changes, node activation and node clicks.
- Custom node formats in `rary-format-functions`.
- Mouse: select, frame selection, move, resize, link from the port, pan, zoom at the pointer.
- Keyboard: navigation, nudge, new node, link, edge labels, delete, zoom and pan.
- Undo and redo for each board, with grouped steps.
- Theme colors and font from the Emacs faces.
- Org and Markdown nodes (`rary-text`): rendered text, clickable links, an editor over the node.
- Nodes that show an Org heading or a file, with live sync, refresh, visit source and detach.
- Board files (`rary-file`): `.rary` JSON files with one node or edge on each line.
- `find-file`, `save-buffer`, `write-file` and `revert-buffer` work on board files; saves are atomic.
- `rary-build-module` builds and loads the module; rary loads without the module.
- Context menu on the right click, the menu key and `S-<f10>`, for nodes, edges and the background; client packages add items with `rary-context-menu-functions`.
- Copy, cut, paste and duplicate of nodes with their edges, also between two boards; the copy puts the text in the kill ring; paste of the last kill as an Org node.
- Node colors from the option `rary-colors` (`c`), rename (`r`), bring to front.
- A double click or `RET` on a node loads `rary-text` when no function opens an editor, so `make demo` can edit the nodes.
- The node editor in a side window (`o`, or `rary-text-edit-display` set to `side-window`).
- Demos (`rary-demo`, `rary-text-demo`) and benchmarks.
- Edge kind `flow`: dashes that move from the source to the target, in the context menu and in board files.
- An animation clock for each board that runs only while the board is shown and has something to animate; the option `rary-animate` turns all animations off.
- `rary-animate-view`: view moves with an ease-in-out motion; `f`, `0`, `+`, `-` and the keyboard navigation use it.
- `rary-fade-node`; new, pasted and duplicated nodes fade in.
- Minimap (`m`, `rary-toggle-minimap`, option `rary-minimap`): a press centers the view, a drag moves it.
- Auto layout (`L`, `rary-layout`): a force-directed layout without overlaps, animated, one undo step, stopped by any input.
- `rary-showcase` and `make showcase`: a film in which rary draws the call graph of its own source code.
- Image nodes (kind `"image"`, `rary-core-set-node-image`): an SVG or PNG file with a tint and a mirror, on the bottom of the node box, with a label below; a dashed box with a "?" when the file cannot be read.
- Backdrop (`rary-core-set-backdrop`): world rectangles with vertical gradients below the scene, in place of the dots.
- HUD (`rary-core-set-hud`): texts at fixed places on the canvas, with an outline in the background color.
- Example `sprites` (`out/sprites.png`) and a sprite case in the renderer benchmark.
- Node slots `image`, `tint` and `flip` for image nodes, with undo, copy and paste, and in board files.
- `rary-text-edit-entry`: the node editor on an Org heading from a marker, for client packages; the hook `rary-text-edit-closed-functions` runs when an editor closes.
- `rary-set-backdrop` and `rary-set-hud`: the backdrop and the HUD texts from Lisp; `rary-clear` keeps them.
- `rary-hover-functions` and `rary-hovered`: the element under the pointer, with one call for each change; a mouse movement does not stop the animations.
- `rary-drop-functions`: the moved node IDs at the end of a node drag, in the undo step of the drag.
- `rary-run-animation` and `rary-stop-animation`: animations of client packages on the clock of the board.
- Decor (`rary-core-set-decor`, `rary-set-decor`): rectangles, ellipses, polygons and lines in world units, below the edges or above the nodes, with plain, linear or radial fills, a parallax in x, and a saturation operator to show a part of the scene in gray.
- Popover (`rary-core-set-popover`, `rary-show-popover`, `rary-hide-popover`, `rary-popover`): a card above a node with a title, a subtitle and icon buttons; `rary-hit` and the hover give `(popover ID KEY)`, and a click on a button runs `rary-popover-functions`.
- Example `scene` (`out/scene.png`, `out/scene-dark.png`) and a decor case in the renderer benchmark.
- Labels of image nodes as text (`rary-core-set-image-label-style`, `rary-set-image-label-style`): semibold text with no pill, a color, an outline and a size; a selected node keeps the color of its label.
- `rary-core-set-hud-style` and `rary-set-hud-style`: the color and the width of the outline of the HUD texts, or no outline.
- `rary-core-set-text-min-px` and `rary-set-text-min-px`: the screen size under which text shows as bars.
- Node kind `caption`: the text only, centered in its box; the pointer, the selection, the keyboard navigation, the layout and the minimap skip it.
- `rary-refresh-theme`: send the theme of `rary-theme-function` again and redraw.

### Changed

- Delete (key and menu) asks for a confirmation, and Cancel in the editor asks before it drops changed text. A call from Lisp does not ask.
- Cancel in the editor of a referenced node keeps the source buffer marked as modified: its unsaved changes stay visible.
- The Move button of the editor names its next place with an icon: To right, To bottom, To float.
- The editor child frame is at least 520 x 320 pixels (`rary-text-edit-min-size`) and stays in the board frame; drag its header line to move it and its border to resize it. The header line has the buttons Save, Cancel and Move (keys in their tooltips), for all editor places. A press on the board outside a child frame editor saves and closes it. `C-c C-d` (`rary-text-edit-cycle-display`) moves the same editor buffer to the right side window, to a bottom side window and back to the child frame, and the next editors of the session open there; `rary-text-edit-to-side`, `rary-text-edit-to-bottom`, `rary-text-edit-to-frame`; the new place `bottom-window` of `rary-text-edit-display`; "Edit at the bottom" in the node menu.
- A selected image node has a halo on the ground in the selection color, and no border, glow, port or resize handle.
- The mouse pointer shows what a press does: a hand over nodes, edges and the minimap, a left-right arrow over the resize handle, an arrow over the background, a hand during a pan.
- New nodes (`n`, double click, Paste text as node, `rary-demo`) have the format of the new option `rary-default-format`, `org` by default, so their editor is in Org mode; `rary-add-node` still defaults to `plain`. A board loads `rary-text` when it first shows an `org` or `markdown` node.
- `C-c C-c` in an Org editor runs the Org action on a check box, a table, a heading with tags, or a `#+BEGIN_SRC`, `#+CALL` or `#+TBLFM` line, and saves and closes everywhere else.
- A long edge label wraps at word boundaries on at most 4 lines of at most 260 world units, centered, in a box with rounded corners; only a longer label ends with an ellipsis. An empty or blank answer to `rary-edit-edge-label` removes the label.
