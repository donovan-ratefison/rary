# Module API (`rary-core`)

This file is the contract between the Elisp side (`rary.el`) and the Rust
module (`rary-core`). The Elisp side owns the model. The module keeps a copy
of the scene, draws it, and answers geometry questions.

Rules:

- All coordinates are world coordinates (floats or integers), unless the text
  says "pixel".
- An identifier (ID) is a non-empty string. It is unique in its board for
  nodes, and unique in its board for edges.
- A color is an integer `#xRRGGBB`, or nil for the default of the theme.
- A function signals a Lisp error when an argument is bad (unknown board,
  unknown ID, bad vector length). It never panics.
- The signatures below are frozen. A new need gets a new function.

## Boards

| Function | Result |
|---|---|
| `(rary-core-board-create)` | A new board handle (integer). |
| `(rary-core-board-free BOARD)` | Free the scene of BOARD. Nil. |

## Scene

Node vector: `[ID X Y W H TITLE MARKUP KIND COLOR]`

- `TITLE`: plain string. An empty string means no title.
- `MARKUP`: Pango markup string (the body). If the markup is not valid, the
  module shows it as plain text.
- `KIND`: string. `"card"` (default look), `"text"` (text only, no fill, no
  border), `"frame"` (a titled region for other nodes). An unknown kind is
  drawn as `"card"`.

Edge vector: `[ID FROM-ID TO-ID LABEL KIND]`

- `LABEL`: plain string. An empty string means no label.
- `KIND`: string. `"arrow"` (default), `"line"`, `"dashed"`. An unknown kind
  is drawn as `"arrow"`.
- An edge with an unknown node ID is kept but not drawn.

| Function | Effect |
|---|---|
| `(rary-core-set-nodes BOARD NODES)` | Replace all nodes. NODES is a vector of node vectors in z-order (the last node is on top). Return the count. |
| `(rary-core-set-edges BOARD EDGES)` | Replace all edges. EDGES is a vector of edge vectors. Return the count. |
| `(rary-core-put-node BOARD NODE)` | Add the node on top, or replace the node with the same ID and keep its z-order. |
| `(rary-core-remove-node BOARD ID)` | Remove the node. Edges are not removed (the Elisp side removes them). |
| `(rary-core-move-node BOARD ID X Y)` | Set the position of a node. This is the fast path for a drag. |
| `(rary-core-raise-node BOARD ID)` | Move the node to the top of the z-order. |
| `(rary-core-put-edge BOARD EDGE)` | Add the edge, or replace the edge with the same ID. |
| `(rary-core-remove-edge BOARD ID)` | Remove the edge. |
| `(rary-core-set-selection BOARD NODE-IDS EDGE-IDS)` | Replace the selection. Each argument is a vector of ID strings. Unknown IDs are ignored. |
| `(rary-core-set-overlay BOARD RECT LINE)` | Temporary drawing above the scene. RECT is `[X Y W H]` or nil (selection frame). LINE is `[X0 Y0 X1 Y1]` or nil (edge in creation). |
| `(rary-core-set-theme BOARD THEME)` | Set the colors and the font. See below. |

Theme vector: `[BACKGROUND NODE-FILL NODE-BORDER TITLE TEXT EDGE SELECTION FONT]`

- The first seven elements are colors (integers, not nil).
- `FONT` is a Pango font description string, for example `"Sans 10"`. The
  title uses the bold variant of this font.

## Drawing

`(rary-core-render BOARD CANVAS WIDTH HEIGHT VIEW-X VIEW-Y ZOOM)`

- Draw the full frame into the pixel buffer of the canvas image CANVAS.
- WIDTH and HEIGHT are the canvas size in pixels. They must be equal to the
  size of the canvas data.
- VIEW-X, VIEW-Y: the world point at the top left pixel.
- ZOOM: pixels per world unit. The Elisp side multiplies the zoom of the user
  by the scale factor of the screen.
- Return the draw time in milliseconds (float).

## Geometry questions

| Function | Result |
|---|---|
| `(rary-core-hit BOARD X Y TOLERANCE)` | The top element at the world point X, Y, or nil. See below. |
| `(rary-core-text-height BOARD ID)` | The height in world units that node ID needs to show all its title and body at its current width. |
| `(rary-core-text-index-at BOARD ID X Y)` | The character index (0-based, in the body text without the markup tags) under the world point X, Y, or nil when the point is not on body text. |

Result of `rary-core-hit`: a vector `[TYPE ID PART]` of three strings.

| TYPE | PART | Meaning |
|---|---|---|
| `"node"` | `"body"` | The point is on the node. |
| `"node"` | `"port"` | The point is on the link port of a selected node. A drag from the port makes an edge. |
| `"node"` | `"resize"` | The point is on the resize handle of a selected node (bottom right corner). |
| `"edge"` | `""` | The point is at TOLERANCE world units or less from the edge. |

A port and a resize handle exist only on a selected node. A node wins over an
edge. A node of kind `"frame"` is hit only on its border and its title, so
that a click in a frame reaches the nodes and the background in it.
