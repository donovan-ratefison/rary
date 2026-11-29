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
- `KIND`: string. `"arrow"` (default), `"line"`, `"dashed"`, `"flow"`. An
  unknown kind is drawn as `"arrow"`. `"flow"` is an arrow on a faint track
  with dashes that move from the source to the target at 40 logical pixels
  per second of the board clock (`rary-core-set-time`).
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
| `(rary-core-set-pixel-scale BOARD SCALE)` | Set the screen pixels per logical pixel (the scale factor of the frame, 0.5 to 8, default 1). The pixel sizes of the look (lines, port, resize handle, arrow heads, text thresholds) are logical pixels. |
| `(rary-core-set-node-opacity BOARD ID ALPHA)` | Set the opacity of node ID, a number from 0.0 to 1.0 (default 1.0). The node and its text draw with this opacity. An edge draws with the smaller opacity of its two nodes. A node at 0.0 does not draw, but the hit test still finds it. `put-node` keeps the opacity, `set-nodes` sets it back to 1.0. For fade-in animations. |
| `(rary-core-set-time BOARD SECONDS)` | Set the board clock (a float). It sets the phase of the dashes of `"flow"` edges. A render without a clock change draws the same frame. |
| `(rary-core-set-minimap BOARD FLAG)` | When FLAG is non-nil, each render draws a minimap in the bottom right corner. Nil removes it. |

Theme vector: `[BACKGROUND NODE-FILL NODE-BORDER TITLE TEXT EDGE SELECTION FONT]`

- The first seven elements are colors (integers, not nil).
- `FONT` is a Pango font description string, for example `"Sans 10"`. The
  title uses the semibold variant of this font (bold when the font has no
  semibold face).

## Drawing

`(rary-core-render BOARD CANVAS WIDTH HEIGHT VIEW-X VIEW-Y ZOOM)`

- Draw the full frame into the pixel buffer of the canvas image CANVAS.
- WIDTH and HEIGHT are the canvas size in pixels. They must be equal to the
  size of the canvas data.
- VIEW-X, VIEW-Y: the world point at the top left pixel.
- ZOOM: pixels per world unit. The Elisp side multiplies the zoom of the user
  by the scale factor of the screen.
- Return the draw time in milliseconds (float).

Look (all colors come from the theme, so light and dark themes both work):

- Background: the background color with dots in the edge color every 24
  world units. When the dots are closer than 12 logical pixels, the spacing
  doubles; between two spacings, the dots of the finer spacing fade.
- `"card"`: rounded fill, 1 pixel border, semibold title, body below, and a
  soft shadow (no shadow when the corner radius is under 4 logical pixels on
  screen). A COLOR is the fill, and the border is the fill mixed with the
  title color. When the theme title color has a poor contrast on the fill
  (WCAG ratio under 4.5), the text is dark or light, chosen by the luminance
  of the fill. When only the body color has a poor contrast, the body is the
  title color mixed with the fill.
- `"frame"`: thin rounded border, very light fill of COLOR or of the theme
  border color, title above the top left corner in the text color.
- A selected node has a 2 pixel border in the selection color, a soft glow
  in the selection color around it, a port (disc at the middle of the right
  side) and a resize handle (square centered on the bottom right corner).
  They have a constant size in pixels.
- An edge goes between the facing sides of its nodes, on the axis with the
  larger gap (right to left, bottom to top, and the reverse), as a Bezier
  curve. `"arrow"`, `"dashed"` and `"flow"` have an arrow
  head at the target. A selected edge, and an edge of a selected node, draws
  in the selection color. The label is at the middle of the curve, in a
  rounded box on the background color.
- Minimap (when it is on): a rounded panel of 200 x 140 logical pixels,
  12 logical pixels from the bottom right corner, on the node fill color
  with a slight transparency, a border and a shadow. It shows the box of all
  nodes and of the visible view: each node is a rectangle in its color (a
  node without a color in the border color, a frame light), and the visible
  view is a rectangle in the selection color.
- The body wraps at word boundaries in the width of the node. Pango breaks a
  line that is wider than the node at a character, also in a `<tt>` table
  line or an `allow_breaks="false"` span (tested with Pango 1.56): make the
  node wide enough for a table.
- Text smaller than 7 logical pixels shows as placeholder bars. The text
  draws at a zoom of sqrt(1.1)^k, the largest step that is not larger than
  ZOOM (at most 4.9 % smaller). The zoom steps of x 1.1 are exact.

## Geometry questions

| Function | Result |
|---|---|
| `(rary-core-hit BOARD X Y TOLERANCE)` | The top element at the world point X, Y, or nil. See below. |
| `(rary-core-text-height BOARD ID)` | The height in world units that node ID needs to show all its title and body at its current width. With this height, the draw shows all the body at every zoom. |
| `(rary-core-text-index-at BOARD ID X Y)` | The character index (0-based, in the body text without the markup tags) under the world point X, Y, or nil when the point is not on body text. |
| `(rary-core-bounds BOARD)` | The bounding box `[X Y W H]` of all nodes (floats), or nil for a board without nodes. |
| `(rary-core-minimap-hit BOARD PX PY)` | For the pixel PX, PY of the last render, the world point `[X Y]` (floats) that the minimap shows there, or nil when the pixel is outside the minimap panel, the minimap is off, or the board has no nodes. A pixel in the panel but outside the box of the nodes and the view gives a world point outside that box, so a drag can go on to the edge of the panel. |

Result of `rary-core-hit`: a vector `[TYPE ID PART]` of three strings.

| TYPE | PART | Meaning |
|---|---|---|
| `"node"` | `"body"` | The point is on the node. |
| `"node"` | `"port"` | The point is on the link port of a selected node. A drag from the port makes an edge. |
| `"node"` | `"resize"` | The point is on the resize handle of a selected node (bottom right corner). |
| `"edge"` | `""` | The point is at TOLERANCE world units or less from the edge. |

A port and a resize handle exist only on a selected node. Their size is in
pixels at the zoom and pixel scale of the last `rary-core-render` (zoom 1
before the first one), plus TOLERANCE. A node wins over an edge. The edge
test uses the curve that the draw uses. A node of kind `"frame"` is hit only on its border and its title, so
that a click in a frame reaches the nodes and the background in it.
