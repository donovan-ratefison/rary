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
- Demos (`rary-demo`, `rary-text-demo`) and benchmarks.
