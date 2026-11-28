//! Renderer: keeps a scene, draws it into an ARGB32 pixel buffer with Cairo and Pango,
//! and answers geometry questions. This module does not use the `emacs` crate.

use std::collections::{HashMap, HashSet};

use cairo::{Context, Format, ImageSurface};
use pango::prelude::*;

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum NodeKind {
    Card,
    Text,
    Frame,
}

impl NodeKind {
    /// An unknown kind is a card.
    pub fn parse(s: &str) -> Self {
        match s {
            "text" => NodeKind::Text,
            "frame" => NodeKind::Frame,
            _ => NodeKind::Card,
        }
    }
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum EdgeKind {
    Arrow,
    Line,
    Dashed,
}

impl EdgeKind {
    /// An unknown kind is an arrow.
    pub fn parse(s: &str) -> Self {
        match s {
            "line" => EdgeKind::Line,
            "dashed" => EdgeKind::Dashed,
            _ => EdgeKind::Arrow,
        }
    }
}

#[derive(Clone, PartialEq, Debug)]
pub struct Node {
    pub id: String,
    pub x: f64,
    pub y: f64,
    pub w: f64,
    pub h: f64,
    /// Plain text. Empty means no title.
    pub title: String,
    /// Pango markup. Invalid markup shows as plain text.
    pub markup: String,
    pub kind: NodeKind,
    /// Fill color as 0xRRGGBB. None uses the theme.
    pub color: Option<u32>,
}

impl Node {
    /// True when a change from `self` to `other` needs new layouts.
    fn same_text(&self, other: &Node) -> bool {
        self.title == other.title && self.markup == other.markup && self.kind == other.kind
            && self.w == other.w && self.h == other.h
    }
}

#[derive(Clone, PartialEq, Debug)]
pub struct Edge {
    pub id: String,
    pub from: String,
    pub to: String,
    /// Plain text. Empty means no label.
    pub label: String,
    pub kind: EdgeKind,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Theme {
    pub background: u32,
    pub fill: u32,
    pub border: u32,
    pub title: u32,
    pub text: u32,
    pub edge: u32,
    pub selection: u32,
    /// Pango font description. The title uses its bold variant.
    pub font: String,
}

impl Default for Theme {
    /// The colors of the spike.
    fn default() -> Self {
        Theme {
            background: 0xf6f7f9,
            fill: 0xffffff,
            border: 0xc5cbd6,
            title: 0x1f2937,
            text: 0x4b5563,
            edge: 0x8a94a6,
            selection: 0x2563eb,
            font: "Sans 10".into(),
        }
    }
}

#[derive(Clone, Copy)]
pub struct View {
    pub x: f64,
    pub y: f64,
    pub zoom: f64,
}

/// The cached text of a node, laid out in world units.
struct Text {
    title: pango::Layout,
    body: pango::Layout,
    /// Height of the title, 0 without a title.
    title_h: f64,
    /// Top of the body below the top of the node.
    body_top: f64,
    /// True when title and body stay inside the node, so the draw needs no clip.
    fits: bool,
    /// Placeholder bars of the text lines [X Y W H], from the top left of the node.
    bars: Vec<[f64; 4]>,
}

struct Slot {
    node: Node,
    /// Made lazily.
    text: Option<Text>,
}

pub struct Scene {
    /// Nodes in z-order: the last node is on top.
    slots: Vec<Slot>,
    /// Node ID to index in `slots`.
    index: HashMap<String, usize>,
    // ponytail: linear search by edge ID in put/remove, add an index if boards get many edges.
    pub edges: Vec<Edge>,
    pub selected_nodes: HashSet<String>,
    pub selected_edges: HashSet<String>,
    /// Selection frame [X Y W H].
    pub overlay_rect: Option<[f64; 4]>,
    /// Edge in creation [X0 Y0 X1 Y1].
    pub overlay_line: Option<[f64; 4]>,
    theme: Theme,
    font: pango::FontDescription,
    bold: pango::FontDescription,
    // ponytail: put_edge and remove_edge leave unused labels here until the next
    // set_edges or font change; key by edge ID if boards change labels very often.
    /// Edge label layouts by label text.
    labels: HashMap<String, pango::Layout>,
    /// Zoom of the last frame. The hit test uses it for the pixel sizes of the handles.
    zoom: f64,
    /// Screen pixels per logical pixel. The pixel sizes (lines, handles, arrow heads,
    /// text thresholds) are logical pixels.
    pub pixel_scale: f64,
    /// Number of nodes drawn (not culled) in the last frame.
    pub drawn: usize,
    pango: pango::Context,
}

const PAD: f64 = 10.0;
const RADIUS: f64 = 8.0;
/// Space between the title and the body, in world units.
const TITLE_GAP: f64 = 4.0;
/// Space between a frame and its title, in world units.
const GAP: f64 = 4.0;
/// Fill opacity of a frame.
const FRAME_ALPHA: f64 = 0.07;
/// Maximum width of an edge label, in world units.
const LABEL_W: f64 = 200.0;
// Pixel sizes: they stay the same on screen at all zooms.
/// Radius of the link port.
const PORT_PX: f64 = 5.0;
/// Side of the resize handle.
const HANDLE_PX: f64 = 9.0;
/// Border width of the resize handle.
const HANDLE_BORDER_PX: f64 = 2.0;
/// Length of an arrow head.
const HEAD_PX: f64 = 9.0;
/// Pixels per point at the Pango resolution (96 dpi).
const PX_PER_PT: f64 = 96.0 / 72.0;
/// Text zoom step. The text draws at a zoom of TEXT_STEP^k, the largest one that is not
/// larger than the view zoom. Cairo keeps the glyphs of each scale, so a continuous zoom
/// makes new glyphs only at each step. The zoom steps of rary.el (x 1.1) are on this grid.
const TEXT_STEP: f64 = 1.048_808_848_170_151_6; // sqrt(1.1)
/// Text smaller than this on screen is not readable: it shows as placeholder bars.
const MIN_TEXT_PX: f64 = 7.0;
/// Text smaller than this on screen does not show at all.
const MIN_BAR_PX: f64 = 2.0;

fn rgb(cr: &Context, c: u32) {
    let f = |s: u32| ((c >> s) & 0xff) as f64 / 255.0;
    cr.set_source_rgb(f(16), f(8), f(0));
}

fn rgba(cr: &Context, c: u32, a: f64) {
    let f = |s: u32| ((c >> s) & 0xff) as f64 / 255.0;
    cr.set_source_rgba(f(16), f(8), f(0), a);
}

/// Relative luminance of a color (WCAG 2).
fn luminance(c: u32) -> f64 {
    let f = |s: u32| {
        let v = ((c >> s) & 0xff) as f64 / 255.0;
        if v <= 0.03928 { v / 12.92 } else { ((v + 0.055) / 1.055).powf(2.4) }
    };
    0.2126 * f(16) + 0.7152 * f(8) + 0.0722 * f(0)
}

/// Contrast ratio of two colors (WCAG 2): 1 to 21.
fn contrast(a: u32, b: u32) -> f64 {
    let (la, lb) = (luminance(a), luminance(b));
    (la.max(lb) + 0.05) / (la.min(lb) + 0.05)
}

/// Title and body colors on FILL. The theme colors when they are readable on FILL,
/// else dark or light text, chosen by the luminance of FILL.
fn text_colors(t: &Theme, fill: u32) -> (u32, u32) {
    if contrast(t.title, fill) >= 4.5 {
        (t.title, t.text)
    } else if contrast(0x000000, fill) >= contrast(0xffffff, fill) {
        (0x18181b, 0x3f3f46)
    } else {
        (0xfafafa, 0xd4d4d8)
    }
}

/// Zoom at which the text draws for the view zoom Z and the pixel scale SCALE.
/// The text is at most 4.9 % smaller than at Z, and never larger, so it stays in its node.
fn text_zoom(z: f64, scale: f64) -> f64 {
    // The small term keeps a grid zoom made by repeated products on its own step.
    scale * TEXT_STEP.powf(((z / scale).ln() / TEXT_STEP.ln() + 1e-6).floor())
}

fn units(v: i32) -> f64 {
    v as f64 / pango::SCALE as f64
}

/// Show valid markup with its tags, and other text as plain text.
fn set_body(layout: &pango::Layout, markup: &str) {
    if pango::parse_markup(markup, '\0').is_ok() {
        layout.set_markup(markup);
    } else {
        layout.set_text(markup);
    }
}

fn new_layout(pango: &pango::Context, font: &pango::FontDescription, width: f64) -> pango::Layout {
    let l = pango::Layout::new(pango);
    l.set_font_description(Some(font));
    l.set_width((width.max(1.0) * pango::SCALE as f64) as i32);
    l
}

/// Body layout of node N at its full height (no ellipsis).
fn body_layout(pango: &pango::Context, font: &pango::FontDescription, n: &Node) -> pango::Layout {
    let body = new_layout(pango, font, inner_width(n));
    // Wrap at word boundaries first. Pango breaks a word, a `<tt>` line or an
    // `allow_breaks="false"` span when it is wider than the node: it always keeps the width.
    body.set_wrap(pango::WrapMode::WordChar);
    set_body(&body, &n.markup);
    body
}

/// Width available for the text of a node.
fn inner_width(n: &Node) -> f64 {
    if n.kind == NodeKind::Frame { n.w } else { n.w - 2.0 * PAD }
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Side {
    Left,
    Right,
    Top,
    Bottom,
}

/// Anchor sides of an edge from A to B: the facing sides on the axis with the larger gap.
fn sides(a: &Node, b: &Node) -> (Side, Side) {
    let gap_x = (b.x - a.x - a.w).max(a.x - b.x - b.w);
    let gap_y = (b.y - a.y - a.h).max(a.y - b.y - b.h);
    if gap_x >= gap_y {
        if b.x + b.w / 2.0 >= a.x + a.w / 2.0 { (Side::Right, Side::Left) } else { (Side::Left, Side::Right) }
    } else if b.y + b.h / 2.0 >= a.y + a.h / 2.0 {
        (Side::Bottom, Side::Top)
    } else {
        (Side::Top, Side::Bottom)
    }
}

/// Middle of side S of node N, and the outward unit normal of S.
fn anchor(n: &Node, s: Side) -> ((f64, f64), (f64, f64)) {
    match s {
        Side::Left => ((n.x, n.y + n.h / 2.0), (-1.0, 0.0)),
        Side::Right => ((n.x + n.w, n.y + n.h / 2.0), (1.0, 0.0)),
        Side::Top => ((n.x + n.w / 2.0, n.y), (0.0, -1.0)),
        Side::Bottom => ((n.x + n.w / 2.0, n.y + n.h), (0.0, 1.0)),
    }
}

/// Bezier control points of the edge from A to B. The drawing and the hit test use it.
fn curve(a: &Node, b: &Node) -> [(f64, f64); 4] {
    let (sa, sb) = sides(a, b);
    let (p0, n0) = anchor(a, sa);
    let (p3, n3) = anchor(b, sb);
    // Distance along the axis of the sides.
    let along = ((p3.0 - p0.0) * n0.0 + (p3.1 - p0.1) * n0.1).abs();
    let d = (along / 2.0).max(24.0);
    [p0, (p0.0 + n0.0 * d, p0.1 + n0.1 * d), (p3.0 + n3.0 * d, p3.1 + n3.1 * d), p3]
}

/// Curve of the edge in creation: it leaves the port to the right and points at X1, Y1.
fn overlay_curve([x0, y0, x1, y1]: [f64; 4]) -> [(f64, f64); 4] {
    let d = ((x1 - x0).abs() / 2.0).max(24.0);
    [(x0, y0), (x0 + d, y0), (x1, y1), (x1, y1)]
}

fn bezier(p: &[(f64, f64); 4], t: f64) -> (f64, f64) {
    let u = 1.0 - t;
    let (a, b, c, d) = (u * u * u, 3.0 * u * u * t, 3.0 * u * t * t, t * t * t);
    (a * p[0].0 + b * p[1].0 + c * p[2].0 + d * p[3].0, a * p[0].1 + b * p[1].1 + c * p[2].1 + d * p[3].1)
}

/// Unit direction of the curve at its end.
fn end_direction(p: &[(f64, f64); 4]) -> (f64, f64) {
    for q in [p[2], p[1], p[0]] {
        let (dx, dy) = (p[3].0 - q.0, p[3].1 - q.1);
        let len = (dx * dx + dy * dy).sqrt();
        if len > 1e-9 {
            return (dx / len, dy / len);
        }
    }
    (1.0, 0.0)
}

/// Arrow head of length LEN at the end of the curve: tip, then the two base corners.
fn arrow_head(p: &[(f64, f64); 4], len: f64) -> [(f64, f64); 3] {
    let (ux, uy) = end_direction(p);
    let (bx, by) = (p[3].0 - ux * len, p[3].1 - uy * len);
    let half = len * 0.5;
    [p[3], (bx - uy * half, by + ux * half), (bx + uy * half, by - ux * half)]
}

/// The part of curve P that ends at distance CUT from the end of P (de Casteljau split).
/// It is the same curve, so the hit test stays true to the drawing.
fn cut_end(p: &[(f64, f64); 4], cut: f64) -> [(f64, f64); 4] {
    let dist = |t| {
        let q = bezier(p, t);
        ((q.0 - p[3].0).powi(2) + (q.1 - p[3].1).powi(2)).sqrt()
    };
    let (mut t, mut hi) = (0.0, 1.0);
    for _ in 0..16 {
        let m = (t + hi) / 2.0;
        if dist(m) > cut { t = m } else { hi = m }
    }
    let lerp = |a: (f64, f64), b: (f64, f64)| (a.0 + (b.0 - a.0) * t, a.1 + (b.1 - a.1) * t);
    let (a, b, c) = (lerp(p[0], p[1]), lerp(p[1], p[2]), lerp(p[2], p[3]));
    let (d, e) = (lerp(a, b), lerp(b, c));
    [p[0], a, d, lerp(d, e)]
}

/// Adds the curve to the path. With a head of length LEN, the curve stops under the
/// head, so that the line does not show past the tip.
fn add_curve(cr: &Context, p: &[(f64, f64); 4], head: Option<f64>) {
    let q = head.map_or(*p, |len| cut_end(p, len * 0.7));
    cr.move_to(q[0].0, q[0].1);
    cr.curve_to(q[1].0, q[1].1, q[2].0, q[2].1, q[3].0, q[3].1);
}

fn add_head(cr: &Context, p: &[(f64, f64); 4], len: f64) {
    let [a, b, c] = arrow_head(p, len);
    cr.move_to(a.0, a.1);
    cr.line_to(b.0, b.1);
    cr.line_to(c.0, c.1);
    cr.close_path();
}

/// Distance from point P to the segment A B.
fn segment_distance(p: (f64, f64), a: (f64, f64), b: (f64, f64)) -> f64 {
    let (dx, dy) = (b.0 - a.0, b.1 - a.1);
    let len2 = dx * dx + dy * dy;
    let t = if len2 > 0.0 { (((p.0 - a.0) * dx + (p.1 - a.1) * dy) / len2).clamp(0.0, 1.0) } else { 0.0 };
    ((p.0 - a.0 - t * dx).powi(2) + (p.1 - a.1 - t * dy).powi(2)).sqrt()
}

/// Distance from point P to the curve, on 32 segments.
fn curve_distance(p: (f64, f64), c: &[(f64, f64); 4]) -> f64 {
    let mut prev = c[0];
    let mut best = f64::INFINITY;
    for k in 1..=32 {
        let q = bezier(c, k as f64 / 32.0);
        best = best.min(segment_distance(p, prev, q));
        prev = q;
    }
    best
}

fn inside(px: f64, py: f64, x: f64, y: f64, w: f64, h: f64) -> bool {
    x <= px && px <= x + w && y <= py && py <= y + h
}

/// Fills a card and its border in few Cairo calls. The sides are boxes on pixel edges,
/// which Cairo fills fast; only the corners are curves. X0 Y0 X1 Y1 are on pixel edges,
/// the corner radius R and the border width B are whole pixels, and R is 0 or at least B.
fn card(cr: &Context, [x0, y0, x1, y1]: [f64; 4], r: f64, b: f64, fill: u32, border: u32) -> Result<(), cairo::Error> {
    let (w, h) = (x1 - x0, y1 - y0);
    rgb(cr, border);
    if r == 0.0 {
        cr.rectangle(x0, y0, w, h);
        cr.fill()?;
        if w > 2.0 * b && h > 2.0 * b {
            rgb(cr, fill);
            cr.rectangle(x0 + b, y0 + b, w - 2.0 * b, h - 2.0 * b);
            cr.fill()?;
        }
        return Ok(());
    }
    let q = std::f64::consts::FRAC_PI_2;
    let corners = [(x1 - r, y0 + r, -q), (x1 - r, y1 - r, 0.0), (x0 + r, y1 - r, q), (x0 + r, y0 + r, 2.0 * q)];
    let pies = |radius: f64| {
        for (cx, cy, a) in corners {
            cr.move_to(cx, cy);
            cr.arc(cx, cy, radius, a, a + q);
            cr.close_path();
        }
        cr.fill()
    };
    cr.rectangle(x0 + r, y0, w - 2.0 * r, b);
    cr.rectangle(x0 + r, y1 - b, w - 2.0 * r, b);
    cr.rectangle(x0, y0 + r, b, h - 2.0 * r);
    cr.rectangle(x1 - b, y0 + r, b, h - 2.0 * r);
    cr.fill()?;
    pies(r)?;
    rgb(cr, fill);
    cr.rectangle(x0 + r, y0 + b, w - 2.0 * r, h - 2.0 * b);
    cr.rectangle(x0 + b, y0 + r, r - b, h - 2.0 * r);
    cr.rectangle(x1 - r, y0 + r, r - b, h - 2.0 * r);
    cr.fill()?;
    pies(r - b)
}

fn rounded(cr: &Context, x: f64, y: f64, w: f64, h: f64, r: f64) {
    let r = r.min(w / 2.0).min(h / 2.0);
    let q = std::f64::consts::FRAC_PI_2;
    cr.new_sub_path();
    cr.arc(x + w - r, y + r, r, -q, 0.0);
    cr.arc(x + w - r, y + h - r, r, 0.0, q);
    cr.arc(x + r, y + h - r, r, q, 2.0 * q);
    cr.arc(x + r, y + r, r, 2.0 * q, 3.0 * q);
    cr.close_path();
}

impl Default for Scene {
    fn default() -> Self {
        let pango = pangocairo::FontMap::new().create_context();
        // Lay out without hinting, so that the text keeps its shape when Cairo scales it.
        let mut opts = cairo::FontOptions::new().expect("cairo font options");
        opts.set_hint_metrics(cairo::HintMetrics::Off);
        opts.set_hint_style(cairo::HintStyle::None);
        pangocairo::functions::context_set_font_options(&pango, Some(&opts));
        pango.set_round_glyph_positions(false);
        let theme = Theme::default();
        let (font, bold) = fonts(&theme.font);
        Scene {
            slots: Vec::new(),
            index: HashMap::new(),
            edges: Vec::new(),
            selected_nodes: HashSet::new(),
            selected_edges: HashSet::new(),
            overlay_rect: None,
            overlay_line: None,
            theme,
            font,
            bold,
            labels: HashMap::new(),
            zoom: 1.0,
            pixel_scale: 1.0,
            drawn: 0,
            pango,
        }
    }
}

fn fonts(desc: &str) -> (pango::FontDescription, pango::FontDescription) {
    let font = pango::FontDescription::from_string(desc);
    let mut bold = font.clone();
    bold.set_weight(pango::Weight::Bold);
    (font, bold)
}

impl Scene {
    /// Nodes in z-order.
    pub fn nodes(&self) -> impl Iterator<Item = &Node> {
        self.slots.iter().map(|s| &s.node)
    }

    pub fn node(&self, id: &str) -> Option<&Node> {
        self.index.get(id).map(|&i| &self.slots[i].node)
    }

    fn reindex(&mut self, from: usize) {
        for i in from..self.slots.len() {
            self.index.insert(self.slots[i].node.id.clone(), i);
        }
    }

    /// Replaces all nodes. Keeps the layouts of a node whose text and size did not change.
    /// Returns the duplicate ID if there is one; the scene does not change then.
    pub fn set_nodes(&mut self, nodes: Vec<Node>) -> Result<(), String> {
        let mut index = HashMap::with_capacity(nodes.len());
        for (i, n) in nodes.iter().enumerate() {
            if index.insert(n.id.clone(), i).is_some() {
                return Err(n.id.clone());
            }
        }
        let mut old: HashMap<String, Slot> = self.slots.drain(..).map(|s| (s.node.id.clone(), s)).collect();
        self.slots = nodes
            .into_iter()
            .map(|node| {
                let text = old.remove(&node.id).filter(|s| s.node.same_text(&node)).and_then(|s| s.text);
                Slot { node, text }
            })
            .collect();
        self.index = index;
        Ok(())
    }

    /// Adds the node on top, or replaces the node with the same ID in its place.
    pub fn put_node(&mut self, node: Node) {
        match self.index.get(&node.id) {
            Some(&i) => {
                let slot = &mut self.slots[i];
                if !slot.node.same_text(&node) {
                    slot.text = None;
                }
                slot.node = node;
            }
            None => {
                self.index.insert(node.id.clone(), self.slots.len());
                self.slots.push(Slot { node, text: None });
            }
        }
    }

    /// Returns false when the ID is unknown.
    pub fn remove_node(&mut self, id: &str) -> bool {
        let Some(i) = self.index.remove(id) else { return false };
        self.slots.remove(i);
        self.selected_nodes.remove(id);
        self.reindex(i);
        true
    }

    /// Returns false when the ID is unknown.
    pub fn move_node(&mut self, id: &str, x: f64, y: f64) -> bool {
        let Some(&i) = self.index.get(id) else { return false };
        let n = &mut self.slots[i].node;
        n.x = x;
        n.y = y;
        true
    }

    /// Moves the node to the top of the z-order. Returns false when the ID is unknown.
    pub fn raise_node(&mut self, id: &str) -> bool {
        let Some(&i) = self.index.get(id) else { return false };
        let slot = self.slots.remove(i);
        self.slots.push(slot);
        self.reindex(i);
        true
    }

    /// Replaces all edges.
    pub fn set_edges(&mut self, edges: Vec<Edge>) {
        self.edges = edges;
        self.labels.clear();
    }

    /// Adds the edge, or replaces the edge with the same ID.
    pub fn put_edge(&mut self, edge: Edge) {
        match self.edges.iter_mut().find(|e| e.id == edge.id) {
            Some(e) => *e = edge,
            None => self.edges.push(edge),
        }
    }

    /// Returns false when the ID is unknown.
    pub fn remove_edge(&mut self, id: &str) -> bool {
        let Some(i) = self.edges.iter().position(|e| e.id == id) else { return false };
        self.edges.remove(i);
        self.selected_edges.remove(id);
        true
    }

    /// Replaces the selection. Unknown IDs are kept but match nothing.
    pub fn set_selection(&mut self, nodes: HashSet<String>, edges: HashSet<String>) {
        self.selected_nodes = nodes;
        self.selected_edges = edges;
    }

    pub fn set_theme(&mut self, theme: Theme) {
        if theme.font != self.theme.font {
            (self.font, self.bold) = fonts(&theme.font);
            for s in &mut self.slots {
                s.text = None;
            }
            self.labels.clear();
        }
        self.theme = theme;
    }

    /// Font size in pixels at zoom 1.
    fn font_px(&self) -> f64 {
        match self.font.size() {
            0 => 10.0 * PX_PER_PT,
            s if self.font.is_size_absolute() => units(s),
            s => units(s) * PX_PER_PT,
        }
    }

    fn text(&mut self, i: usize) -> &Text {
        if self.slots[i].text.is_none() {
            let n = &self.slots[i].node;
            let title = new_layout(&self.pango, &self.bold, inner_width(n));
            title.set_ellipsize(pango::EllipsizeMode::End);
            title.set_single_paragraph_mode(true);
            title.set_text(&n.title);
            let title_h = if n.title.is_empty() { 0.0 } else { units(title.size().1) };
            let body_top = PAD + title_h + if title_h > 0.0 && !n.markup.is_empty() { TITLE_GAP } else { 0.0 };
            // The same layout as `text_height`. A height limit only when the body does not
            // fit: Pango can drop the last line at a limit equal to the height of the text.
            let body = body_layout(&self.pango, &self.font, n);
            let room = n.h - PAD - body_top;
            if units(body.size().1) > room + 0.01 {
                body.set_height(((room * pango::SCALE as f64) as i32).max(1));
                body.set_ellipsize(pango::EllipsizeMode::End);
                // Pango shows at least one line. Show no body when its first line does not fit.
                if units(body.iter().line_extents().1.height()) > room + 0.5 {
                    body.set_text("");
                }
            }
            let (bw, bottom) = match body.text().is_empty() {
                true => (0, PAD + title_h),
                false => (body.size().0, body_top + units(body.size().1)),
            };
            let fits = PAD + units(title.size().0).max(units(bw)) <= n.w + 0.01 && bottom <= n.h + 0.01;
            let mut bars = Vec::new();
            if title_h > 0.0 {
                let (x, y) = if n.kind == NodeKind::Frame { (0.0, -title_h - GAP) } else { (PAD, PAD) };
                bars.push([x, y + title_h * 0.25, units(title.size().0), title_h * 0.5]);
            }
            if n.kind != NodeKind::Frame && !n.markup.is_empty() {
                let mut it = body.iter();
                loop {
                    let (_, r) = it.line_extents();
                    if r.width() > 0 {
                        let (y, h) = (units(r.y()), units(r.height()));
                        bars.push([PAD + units(r.x()), body_top + y + h * 0.3, units(r.width()), h * 0.4]);
                    }
                    if !it.next_line() {
                        break;
                    }
                }
            }
            self.slots[i].text = Some(Text { title, body, title_h, body_top, fits, bars });
        }
        self.slots[i].text.as_ref().unwrap()
    }

    /// Height in world units that node ID needs to show all its title and body.
    pub fn text_height(&mut self, id: &str) -> Option<f64> {
        let i = *self.index.get(id)?;
        let body_top = self.text(i).body_top;
        let n = &self.slots[i].node;
        let body_h = if n.markup.is_empty() { 0.0 } else { units(body_layout(&self.pango, &self.font, n).size().1) };
        Some(body_top + body_h + PAD)
    }

    /// Character index in the body text under the world point X, Y.
    /// The outer None means an unknown ID, the inner None means no body text there.
    pub fn text_index_at(&mut self, id: &str, x: f64, y: f64) -> Option<Option<usize>> {
        let i = *self.index.get(id)?;
        let n = self.slots[i].node.clone();
        if n.kind == NodeKind::Frame || !inside(x, y, n.x, n.y, n.w, n.h) {
            return Some(None);
        }
        // The text draws at the text zoom, from the top left corner of the padding.
        let k = self.zoom / text_zoom(self.zoom, self.pixel_scale) * pango::SCALE as f64;
        let text = self.text(i);
        let (lx, ly) = ((x - n.x - PAD) * k, (y - n.y - PAD) * k - (text.body_top - PAD) * pango::SCALE as f64);
        let (hit, byte, _) = text.body.xy_to_index(lx as i32, ly as i32);
        if !hit {
            return Some(None);
        }
        let body = text.body.text();
        Some(body.as_str().get(..byte as usize).map(|t| t.chars().count()))
    }

    /// The top element at the world point X, Y as (TYPE, ID, PART), or None.
    /// The port and the resize handle have their pixel size at the zoom of the last frame.
    pub fn hit(&mut self, x: f64, y: f64, tol: f64) -> Option<(&'static str, String, &'static str)> {
        let px = self.pixel_scale / self.zoom;
        for i in (0..self.slots.len()).rev() {
            let n = &self.slots[i].node;
            let (nx, ny, w, h) = (n.x, n.y, n.w, n.h);
            if self.selected_nodes.contains(&n.id) {
                if ((x - nx - w).powi(2) + (y - ny - h / 2.0).powi(2)).sqrt() <= PORT_PX * px + tol {
                    return Some(("node", n.id.clone(), "port"));
                }
                let half = HANDLE_PX / 2.0 * px + tol;
                if (x - nx - w).abs() <= half && (y - ny - h).abs() <= half {
                    return Some(("node", n.id.clone(), "resize"));
                }
            }
            let on = if n.kind == NodeKind::Frame {
                let border = inside(x, y, nx - tol, ny - tol, w + 2.0 * tol, h + 2.0 * tol)
                    && !inside(x, y, nx + tol, ny + tol, w - 2.0 * tol, h - 2.0 * tol);
                border || {
                    let t = self.text(i);
                    let tw = units(t.title.size().0);
                    t.title_h > 0.0 && inside(x, y, nx, ny - t.title_h - GAP, tw, t.title_h + GAP)
                }
            } else {
                inside(x, y, nx, ny, w, h)
            };
            if on {
                return Some(("node", self.slots[i].node.id.clone(), "body"));
            }
        }
        let mut best: Option<(f64, &Edge)> = None;
        for e in &self.edges {
            let (Some(a), Some(b)) = (self.node(&e.from), self.node(&e.to)) else { continue };
            let d = curve_distance((x, y), &curve(a, b));
            if d <= tol && best.is_none_or(|(bd, _)| d < bd) {
                best = Some((d, e));
            }
        }
        best.map(|(_, e)| ("edge", e.id.clone(), ""))
    }

    /// Draws the full frame into `pixels`.
    ///
    /// # Safety
    ///
    /// `pixels` must point to `width * height` writable u32 values (ARGB32, row-major),
    /// valid until this function returns.
    pub unsafe fn render(&mut self, pixels: *mut u32, width: i32, height: i32, view: View) -> Result<(), cairo::Error> {
        let surface = unsafe {
            ImageSurface::create_for_data_unsafe(pixels.cast(), Format::ARgb32, width, height, width * 4)?
        };
        let cr = Context::new(&surface)?;
        self.draw(&cr, width as f64, height as f64, view)?;
        drop(cr);
        surface.flush();
        Ok(())
    }

    fn draw(&mut self, cr: &Context, width: f64, height: f64, view: View) -> Result<(), cairo::Error> {
        let z = view.zoom;
        self.zoom = z;
        // World units per screen pixel, and per logical pixel.
        let dev = 1.0 / z;
        let scale = self.pixel_scale;
        let px = scale / z;
        // A width of N logical pixels in whole screen pixels.
        let whole = |n: f64| (n * scale).round().max(1.0) * dev;
        let t = self.theme.clone();
        rgb(cr, t.background);
        cr.paint()?;
        cr.translate(-view.x * z, -view.y * z);
        cr.scale(z, z);
        let world = cr.matrix();
        // Draw text from the world point X, Y at the text zoom. Set `world` back after it.
        let zt = text_zoom(z, scale);
        let text_at = |x: f64, y: f64| {
            cr.set_matrix(cairo::Matrix::new(zt, 0.0, 0.0, zt, (x - view.x) * z, (y - view.y) * z));
            cr.move_to(0.0, 0.0);
        };
        // Visible world rectangle.
        let (vx0, vy0, vx1, vy1) = (view.x, view.y, view.x + width / z, view.y + height / z);
        let outside = |x0: f64, y0: f64, x1: f64, y1: f64| x1 < vx0 || x0 > vx1 || y1 < vy0 || y0 > vy1;
        // Round a world coordinate to the nearest screen pixel edge.
        let snap_x = |v: f64| ((v - view.x) * z).round() * dev + view.x;
        let snap_y = |v: f64| ((v - view.y) * z).round() * dev + view.y;
        let font_px = self.font_px() / px;
        let draw_text = font_px >= MIN_TEXT_PX;
        let draw_bars = !draw_text && font_px >= MIN_BAR_PX;

        // Edges: one stroke and one fill for each group (selected, dashed).
        let mut visible = Vec::new();
        for e in &self.edges {
            let (Some(a), Some(b)) = (self.node(&e.from), self.node(&e.to)) else { continue };
            let p = curve(a, b);
            let xs = p.map(|q| q.0);
            let ys = p.map(|q| q.1);
            let min = |v: [f64; 4]| v.into_iter().fold(f64::INFINITY, f64::min);
            let max = |v: [f64; 4]| v.into_iter().fold(f64::NEG_INFINITY, f64::max);
            if !outside(min(xs), min(ys), max(xs), max(ys)) {
                visible.push((p, e, self.selected_edges.contains(&e.id)));
            }
        }
        let head = HEAD_PX * px;
        let head_of = |e: &Edge| (e.kind != EdgeKind::Line).then_some(head);
        for sel in [false, true] {
            for dashed in [false, true] {
                let group = || visible.iter().filter(|(_, e, s)| *s == sel && (e.kind == EdgeKind::Dashed) == dashed);
                if group().next().is_none() {
                    continue;
                }
                for (p, e, _) in group() {
                    add_curve(cr, p, head_of(e));
                }
                rgb(cr, if sel { t.selection } else { t.edge });
                cr.set_line_width((if sel { 2.5 } else { 1.5 }) * px);
                let dash: &[f64] = if dashed { &[5.0 * px, 4.0 * px] } else { &[] };
                cr.set_dash(dash, 0.0);
                cr.stroke()?;
                for (p, _, _) in group().filter(|(_, e, _)| e.kind != EdgeKind::Line) {
                    add_head(cr, p, head * (if sel { 1.15 } else { 1.0 }));
                }
                cr.fill()?;
            }
        }
        cr.set_dash(&[], 0.0);
        if draw_text {
            for (p, e, sel) in visible.iter().filter(|(_, e, _)| !e.label.is_empty()) {
                let l = self.labels.entry(e.label.clone()).or_insert_with(|| {
                    let l = new_layout(&self.pango, &self.font, LABEL_W);
                    l.set_ellipsize(pango::EllipsizeMode::End);
                    l.set_single_paragraph_mode(true);
                    l.set_text(&e.label);
                    l
                });
                let (lw, lh) = (units(l.size().0), units(l.size().1));
                let (mx, my) = bezier(p, 0.5);
                rgb(cr, t.background);
                rounded(cr, mx - lw / 2.0 - 4.0, my - lh / 2.0 - 1.0, lw + 8.0, lh + 2.0, 4.0);
                cr.fill()?;
                rgb(cr, if *sel { t.selection } else { t.text });
                text_at(mx - lw / 2.0, my - lh / 2.0);
                pangocairo::functions::show_layout(cr, l);
                cr.set_matrix(world);
            }
        }

        self.drawn = 0;
        for i in 0..self.slots.len() {
            let nd = &self.slots[i].node;
            let (x, y, w, h, kind) = (nd.x, nd.y, nd.w, nd.h, nd.kind);
            // A frame title is above the frame.
            let top = if kind == NodeKind::Frame { y - 4.0 * PAD } else { y };
            if outside(x, top, x + w, y + h) {
                continue;
            }
            self.drawn += 1;
            let selected = self.selected_nodes.contains(&nd.id);
            let fill = nd.color.unwrap_or(t.fill);
            let border = if selected { t.selection } else { t.border };
            let bw = whole(if selected { 2.0 } else { 1.0 });
            let (x0, y0) = (snap_x(x), snap_y(y));
            let (x1, y1) = (snap_x(x + w).max(x0 + dev), snap_y(y + h).max(y0 + dev));
            // Corner radius in whole screen pixels. Under 2 pixels or the border width, the corners are square.
            let r = (RADIUS * z).min((x1 - x0).min(y1 - y0) * z / 2.0).floor() * dev;
            let r = if r < 2.0 * dev || r < bw { 0.0 } else { r };
            if kind == NodeKind::Card {
                if r >= 4.0 * px {
                    // Small soft shadow: one logical pixel row below the card.
                    rgba(cr, 0x000000, 0.07);
                    cr.rectangle(x0 + r, y1, x1 - x0 - 2.0 * r, whole(1.0));
                    cr.fill()?;
                }
                card(cr, [x0, y0, x1, y1], r, bw, fill, border)?;
            } else if kind == NodeKind::Frame || selected {
                // The border is on pixel centers.
                rounded(cr, x0 + bw / 2.0, y0 + bw / 2.0, x1 - x0 - bw, y1 - y0 - bw, (r - bw / 2.0).max(0.0));
                if kind == NodeKind::Frame {
                    rgba(cr, nd.color.unwrap_or(t.border), FRAME_ALPHA);
                    cr.fill_preserve()?;
                }
                rgb(cr, border);
                cr.set_line_width(bw);
                cr.stroke()?;
            }

            if draw_text || draw_bars {
                let (title_c, text_c) =
                    if kind == NodeKind::Card { text_colors(&t, fill) } else { (t.title, t.text) };
                let text = self.text(i);
                if draw_bars {
                    for b in &text.bars {
                        let (bx, by) = (snap_x(x + b[0]), snap_y(y + b[1]));
                        let (bx1, by1) = (snap_x(x + b[0] + b[2]).max(bx + dev), snap_y(y + b[1] + b[3]).max(by + dev));
                        if kind == NodeKind::Frame || by1 <= y1 {
                            cr.rectangle(bx, by, bx1 - bx, by1 - by);
                        }
                    }
                    rgba(cr, text_c, 0.35);
                    cr.fill()?;
                } else if kind == NodeKind::Frame {
                    if text.title_h > 0.0 {
                        rgb(cr, if selected { t.selection } else { t.title });
                        text_at(x, y - text.title_h - GAP);
                        pangocairo::functions::show_layout(cr, &text.title);
                        cr.set_matrix(world);
                    }
                } else {
                    if !text.fits {
                        cr.save()?;
                        cr.rectangle(x, y, w, h);
                        cr.clip();
                    }
                    text_at(x + PAD, y + PAD);
                    if text.title_h > 0.0 {
                        rgb(cr, title_c);
                        pangocairo::functions::show_layout(cr, &text.title);
                    }
                    rgb(cr, text_c);
                    cr.move_to(0.0, text.body_top - PAD);
                    pangocairo::functions::show_layout(cr, &text.body);
                    if text.fits {
                        cr.set_matrix(world);
                    } else {
                        cr.restore()?;
                    }
                }
            }

            if selected {
                // Port: a disc with a ring in the background color.
                let (cx, cy) = (x + w, y + h / 2.0);
                rgb(cr, t.background);
                cr.arc(cx, cy, (PORT_PX + 1.5) * px, 0.0, std::f64::consts::TAU);
                cr.fill()?;
                rgb(cr, t.selection);
                cr.arc(cx, cy, PORT_PX * px, 0.0, std::f64::consts::TAU);
                cr.fill()?;
                // Resize handle: a hollow square centered on the corner, on pixel edges.
                let (hx, hy) = (snap_x(x + w - HANDLE_PX / 2.0 * px), snap_y(y + h - HANDLE_PX / 2.0 * px));
                let side = whole(HANDLE_PX);
                rgb(cr, t.selection);
                cr.rectangle(hx, hy, side, side);
                cr.fill()?;
                rgb(cr, t.background);
                let b = whole(HANDLE_BORDER_PX);
                cr.rectangle(hx + b, hy + b, side - 2.0 * b, side - 2.0 * b);
                cr.fill()?;
            }
        }

        if let Some([x, y, w, h]) = self.overlay_rect {
            cr.rectangle(x, y, w, h);
            rgba(cr, t.selection, 0.08);
            cr.fill_preserve()?;
            rgb(cr, t.selection);
            cr.set_line_width(px);
            cr.stroke()?;
        }
        if let Some(line) = self.overlay_line {
            let p = overlay_curve(line);
            rgb(cr, t.selection);
            add_curve(cr, &p, Some(head));
            cr.set_line_width(1.5 * px);
            cr.stroke()?;
            add_head(cr, &p, head);
            cr.fill()?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn node(id: &str, x: f64, y: f64) -> Node {
        Node {
            id: id.into(), x, y, w: 100.0, h: 50.0,
            title: "T".into(), markup: String::new(), kind: NodeKind::Card, color: None,
        }
    }

    fn edge(id: &str, from: &str, to: &str) -> Edge {
        Edge { id: id.into(), from: from.into(), to: to.into(), label: String::new(), kind: EdgeKind::Arrow }
    }

    fn ids(s: &Scene) -> Vec<&str> {
        s.nodes().map(|n| n.id.as_str()).collect()
    }

    fn render(s: &mut Scene, w: i32, h: i32, view: View) -> Vec<u32> {
        let mut px = vec![0u32; (w * h) as usize];
        unsafe { s.render(px.as_mut_ptr(), w, h, view) }.unwrap();
        px
    }

    #[test]
    fn node_and_background_colors() {
        let mut scene = Scene::default();
        let n = Node { w: 160.0, h: 160.0, color: Some(0xaabbcc), ..node("a", 20.0, 20.0) };
        scene.set_nodes(vec![n]).unwrap();
        let px = render(&mut scene, 200, 200, View { x: 0.0, y: 0.0, zoom: 1.0 });
        assert_eq!(px[150 * 200 + 100], 0xffaabbcc);
        assert_eq!(px[5 * 200 + 5], 0xfff6f7f9);
        assert_eq!(scene.drawn, 1);
        // Small on screen: the node is a box on pixel edges, with its border and fill.
        let px = render(&mut scene, 200, 200, View { x: 0.0, y: 0.0, zoom: 0.2 });
        assert_eq!(px[4 * 200 + 4], 0xffc5cbd6);
        assert_eq!(px[10 * 200 + 10], 0xffaabbcc);
        assert_eq!(px[3 * 200 + 3], 0xfff6f7f9);
    }

    #[test]
    fn put_remove_move_raise() {
        let mut s = Scene::default();
        s.put_node(node("a", 0.0, 0.0));
        s.put_node(node("b", 0.0, 0.0));
        s.put_node(node("c", 0.0, 0.0));
        s.put_node(Node { title: "new".into(), ..node("a", 5.0, 5.0) });
        assert_eq!(ids(&s), ["a", "b", "c"]);
        assert_eq!(s.node("a").unwrap().title, "new");
        assert!(s.raise_node("a"));
        assert_eq!(ids(&s), ["b", "c", "a"]);
        assert!(s.remove_node("b"));
        assert_eq!(ids(&s), ["c", "a"]);
        assert!(s.move_node("a", 7.0, 8.0));
        assert_eq!((s.node("a").unwrap().x, s.node("a").unwrap().y), (7.0, 8.0));
        assert!(!s.remove_node("b"));
        assert!(!s.move_node("zz", 0.0, 0.0));
        assert!(!s.raise_node("zz"));
        assert_eq!(s.set_nodes(vec![node("x", 0.0, 0.0), node("x", 1.0, 1.0)]), Err("x".into()));
        assert_eq!(ids(&s), ["c", "a"]);
        s.put_edge(edge("e", "c", "a"));
        s.put_edge(Edge { label: "L".into(), ..edge("e", "c", "a") });
        assert_eq!(s.edges.len(), 1);
        assert_eq!(s.edges[0].label, "L");
        assert!(s.remove_edge("e"));
        assert!(!s.remove_edge("e"));
    }

    #[test]
    fn selection_draws_and_hits_handles() {
        let mut s = Scene::default();
        s.put_node(node("a", 0.0, 0.0));
        s.set_selection(["a".to_string()].into(), HashSet::new());
        let px = render(&mut s, 200, 100, View { x: 0.0, y: 0.0, zoom: 1.0 });
        // The border of the resize handle at the bottom right corner, and the port.
        assert_eq!(px[46 * 200 + 96], 0xff2563eb);
        assert_eq!(px[25 * 200 + 100], 0xff2563eb);
        assert_eq!(s.hit(100.0, 25.0, 1.0), Some(("node", "a".into(), "port")));
        assert_eq!(s.hit(95.0, 45.0, 1.0), Some(("node", "a".into(), "resize")));
        assert_eq!(s.hit(88.0, 38.0, 1.0), Some(("node", "a".into(), "body")));
        // The handles keep their pixel size: at zoom 4 the same world point is on the body.
        render(&mut s, 200, 100, View { x: 0.0, y: 0.0, zoom: 4.0 });
        assert_eq!(s.hit(95.0, 45.0, 0.25), Some(("node", "a".into(), "body")));
        assert_eq!(s.hit(99.0, 49.0, 0.25), Some(("node", "a".into(), "resize")));
        s.remove_node("a");
        assert!(s.selected_nodes.is_empty());
    }

    #[test]
    fn hit_node_edge_nothing_frame() {
        let mut s = Scene::default();
        s.put_node(node("a", 0.0, 0.0));
        s.put_node(node("b", 300.0, 0.0));
        s.put_node(node("top", 50.0, 10.0));
        s.put_edge(edge("e", "a", "b"));
        s.put_edge(edge("lost", "a", "nobody"));
        assert_eq!(s.hit(60.0, 20.0, 1.0), Some(("node", "top".into(), "body")));
        assert_eq!(s.hit(5.0, 5.0, 1.0), Some(("node", "a".into(), "body")));
        // The curve goes through the middle point between the two sides.
        assert_eq!(s.hit(200.0, 27.0, 3.0), Some(("edge", "e".into(), "")));
        assert_eq!(s.hit(200.0, 40.0, 3.0), None);
        assert_eq!(s.hit(-50.0, -50.0, 3.0), None);
        let frame = Node { kind: NodeKind::Frame, title: "Group".into(), w: 400.0, h: 300.0, ..node("f", -100.0, -100.0) };
        s.put_node(frame);
        s.raise_node("f");
        // Inside the frame, the click reaches the node under it, and the background.
        assert_eq!(s.hit(5.0, 5.0, 1.0), Some(("node", "a".into(), "body")));
        assert_eq!(s.hit(-50.0, 150.0, 1.0), None);
        assert_eq!(s.hit(-100.5, 0.0, 1.0), Some(("node", "f".into(), "body")));
        assert_eq!(s.hit(-95.0, -105.0, 1.0), Some(("node", "f".into(), "body")));
    }

    #[test]
    fn anchor_sides() {
        let a = node("a", 0.0, 0.0);
        assert_eq!(sides(&a, &node("b", 300.0, 20.0)), (Side::Right, Side::Left));
        assert_eq!(sides(&a, &node("b", -300.0, -20.0)), (Side::Left, Side::Right));
        assert_eq!(sides(&a, &node("b", 30.0, 200.0)), (Side::Bottom, Side::Top));
        assert_eq!(sides(&a, &node("b", -30.0, -200.0)), (Side::Top, Side::Bottom));
        // Diagonal: the larger gap wins (x gap 100, y gap 150).
        assert_eq!(sides(&a, &node("b", 200.0, 200.0)), (Side::Bottom, Side::Top));
        // The curve stays between the nodes: no sample inside A or B.
        for b in [node("b", 300.0, 120.0), node("b", 40.0, -260.0), node("b", -320.0, 10.0)] {
            let c = curve(&a, &b);
            for k in 1..32 {
                let (x, y) = bezier(&c, k as f64 / 32.0);
                assert!(!inside(x, y, a.x + 1.0, a.y + 1.0, a.w - 2.0, a.h - 2.0), "{b:?} {x} {y}");
                assert!(!inside(x, y, b.x + 1.0, b.y + 1.0, b.w - 2.0, b.h - 2.0), "{b:?} {x} {y}");
            }
        }
    }

    #[test]
    fn arrow_geometry() {
        // Bottom to top edge: the head points down at the top side of B.
        let c = curve(&node("a", 0.0, 0.0), &node("b", 0.0, 200.0));
        let [tip, l, r] = arrow_head(&c, 9.0);
        assert_eq!(tip, (50.0, 200.0));
        assert!((l.1 - 191.0).abs() < 1e-9 && (r.1 - 191.0).abs() < 1e-9, "{l:?} {r:?}");
        assert!(((l.0 - r.0).abs() - 9.0).abs() < 1e-9);
        // Head of the edge in creation: along the line to the pointer.
        let [tip, l, r] = arrow_head(&overlay_curve([0.0, 0.0, 100.0, 100.0]), 10.0);
        assert_eq!(tip, (100.0, 100.0));
        let mid = ((l.0 + r.0) / 2.0, (l.1 + r.1) / 2.0);
        assert!(mid.0 < 100.0 && mid.1 < 100.0, "{mid:?}");
    }

    #[test]
    fn edge_hit_follows_drawn_curve() {
        let mut s = Scene::default();
        s.put_node(node("a", 0.0, 0.0));
        s.put_node(node("b", 200.0, 300.0));
        // B is below A: the edge goes from the bottom of A to the top of B.
        s.put_edge(edge("e", "b", "a"));
        let c = curve(s.node("b").unwrap(), s.node("a").unwrap());
        assert_eq!((c[0], c[3]), ((250.0, 300.0), (50.0, 50.0)));
        let (x, y) = bezier(&c, 0.3);
        assert_eq!(s.hit(x + 1.0, y, 2.0), Some(("edge", "e".into(), "")));
        // The straight line between the anchors is far from the curve here.
        assert_eq!(s.hit(250.0 - 0.3 * 200.0, 300.0 - 0.3 * 250.0, 2.0), None);
        // A drawn pixel of the edge is on the curve.
        let px = render(&mut s, 400, 400, View { x: 0.0, y: 0.0, zoom: 1.0 });
        let at = |(x, y): (f64, f64)| px[y as usize * 400 + x as usize];
        assert_ne!(at(bezier(&c, 0.5)), 0xfff6f7f9);
        assert_eq!(at((190.0, 225.0)), 0xfff6f7f9);
        // The cut curve under the head is a part of the same curve.
        let cut = cut_end(&c, 9.0);
        assert!(curve_distance(bezier(&cut, 0.5), &c) < 0.05);
        let end = cut[3];
        assert!((((end.0 - 50.0).powi(2) + (end.1 - 50.0).powi(2)).sqrt() - 9.0).abs() < 0.01);
    }

    #[test]
    fn label_cache() {
        let mut s = Scene::default();
        s.put_node(node("a", 0.0, 0.0));
        s.put_node(node("b", 300.0, 0.0));
        s.put_edge(Edge { label: "one".into(), ..edge("e", "a", "b") });
        let view = View { x: 0.0, y: 0.0, zoom: 1.0 };
        render(&mut s, 400, 100, view);
        assert_eq!(s.labels.keys().collect::<Vec<_>>(), ["one"]);
        s.put_edge(Edge { label: "two".into(), ..edge("e", "a", "b") });
        render(&mut s, 400, 100, view);
        assert_eq!(s.labels["two"].text().as_str(), "two");
        let one = s.labels["one"].clone();
        s.set_theme(Theme { selection: 0xff0000, ..Theme::default() });
        assert!(s.labels["one"] == one, "a color change keeps the layouts");
        s.set_theme(Theme { font: "Sans 20".into(), ..Theme::default() });
        assert!(s.labels.is_empty());
        s.set_edges(Vec::new());
        render(&mut s, 400, 100, view);
        assert!(s.labels.is_empty());
    }

    #[test]
    fn text_contrast() {
        let light = Theme::default();
        let dark = Theme { fill: 0x27272a, title: 0xf4f4f5, text: 0xa1a1aa, ..Theme::default() };
        assert_eq!(text_colors(&light, 0xdbeafe), (light.title, light.text));
        assert_eq!(text_colors(&dark, 0x27272a), (dark.title, dark.text));
        // A light fill in a dark theme gets dark text, a dark fill in a light theme light text.
        assert_eq!(text_colors(&dark, 0xdbeafe).0, 0x18181b);
        assert_eq!(text_colors(&light, 0x1e3a8a).0, 0xfafafa);
        assert!(contrast(0x000000, 0xffffff) > 20.9);
    }

    #[test]
    fn invalid_markup_shows_as_text() {
        let mut s = Scene::default();
        s.put_node(Node { markup: "<b>bold</b> a".into(), h: 80.0, ..node("ok", 0.0, 0.0) });
        s.put_node(Node { markup: "a < b & <i>c".into(), h: 80.0, ..node("bad", 0.0, 0.0) });
        let ok = s.index["ok"];
        let bad = s.index["bad"];
        assert_eq!(s.text(ok).body.text().as_str(), "bold a");
        assert_eq!(s.text(bad).body.text().as_str(), "a < b & <i>c");
    }

    #[test]
    fn text_fits_or_clips() {
        let mut s = Scene::default();
        s.put_node(Node { markup: "short".into(), h: 80.0, ..node("a", 0.0, 0.0) });
        s.put_node(Node { markup: "short".into(), h: 40.0, ..node("b", 0.0, 0.0) });
        assert!(s.text(0).fits);
        // No room for the first body line: no body, and the title fits.
        assert_eq!(s.text(1).body.text().as_str(), "");
        assert!(s.text(1).fits);
        s.put_node(Node { title: "A title that is much too wide".into(), h: 20.0, w: 40.0, ..node("c", 0.0, 0.0) });
        assert!(!s.text(2).fits);
    }

    #[test]
    fn text_height_fits_the_drawn_text() {
        // Org-like bodies: larger headings, `<tt>` lines, tabs, an empty last line.
        // At a height limit equal to the text height, Pango drops the last line of some of them.
        let bodies = [
            "\tindented\n<span size=\"larger\">** Sub heading</span>\n<tt>| a   | 1     |</tt>\n<span size=\"larger\"><b>* Heading</b></span>",
            "<tt>| key | value |</tt>\n<tt>#+begin_src emacs-lisp</tt>\n<tt>| key | value |</tt>\n- item one\nlast line",
            "- item <i>two</i> with <u>under</u>\n<tt>(message \"hi\")</tt>\n\n<tt>#+begin_src emacs-lisp</tt>\n",
            "\tindented\n<tt>| key | value |</tt>",
        ];
        let mut s = Scene::default();
        for body in bodies {
            for w in [150.0, 220.0, 296.2, 300.2, 304.0, 374.7, 403.2] {
                s.put_node(Node { markup: body.into(), w, ..node("a", 0.0, 0.0) });
                let h = s.text_height("a").unwrap();
                s.put_node(Node { markup: body.into(), w, h, ..node("a", 0.0, 0.0) });
                let i = s.index["a"];
                let full = body_layout(&s.pango, &s.font, &s.slots[i].node).line_count();
                let t = s.text(i);
                assert!(!t.body.is_ellipsized() && t.body.line_count() == full, "{body:?} w {w} h {h}");
                assert!(t.fits && t.body_top + units(t.body.size().1) + PAD <= h + 0.01);
            }
        }
        // The text never draws larger than its zoom, so it stays in the node at every zoom.
        for z in [0.3, 0.9, 1.0, 1.1, 1.21, 1.35, 1.7, 2.0, 2.2, 3.1] {
            for scale in [1.0, 1.5, 2.0] {
                let zt = text_zoom(z, scale);
                assert!(zt <= z * (1.0 + 1e-9) && zt > z / TEXT_STEP, "{z} {scale} {zt}");
            }
        }
        // The zoom steps of rary.el are on the grid: the text draws at the exact zoom.
        let mut z = 1.0;
        for _ in 0..12 {
            z *= 1.1;
            assert!((text_zoom(z, 1.0) / z - 1.0).abs() < 1e-9 && (text_zoom(2.0 * z, 2.0) / (2.0 * z) - 1.0).abs() < 1e-9);
        }
    }

    #[test]
    fn pixel_scale_keeps_logical_sizes() {
        let mut s = Scene::default();
        s.put_node(node("a", 0.0, 0.0));
        s.set_selection(["a".to_string()].into(), HashSet::new());
        // Scale 2 and user zoom 1: the module zoom is 2, the port radius is 10 screen pixels.
        s.pixel_scale = 2.0;
        let px = render(&mut s, 400, 200, View { x: 0.0, y: 0.0, zoom: 2.0 });
        assert_eq!(px[50 * 400 + 208], 0xff2563eb);
        assert_eq!(s.hit(103.5, 25.0, 0.0), Some(("node", "a".into(), "port")));
        s.pixel_scale = 1.0;
        render(&mut s, 400, 200, View { x: 0.0, y: 0.0, zoom: 2.0 });
        assert_eq!(s.hit(103.5, 25.0, 0.0), None);
    }

    #[test]
    fn text_height_and_index() {
        let mut s = Scene::default();
        let words = "word ".repeat(60);
        s.put_node(Node { markup: words.clone(), ..node("long", 0.0, 0.0) });
        s.put_node(Node { markup: "x".into(), h: 80.0, ..node("short", 0.0, 0.0) });
        s.put_node(Node { title: String::new(), ..node("empty", 0.0, 0.0) });
        let long = s.text_height("long").unwrap();
        let short = s.text_height("short").unwrap();
        assert!(long > short * 3.0, "{long} {short}");
        assert_eq!(s.text_height("empty"), Some(2.0 * PAD));
        assert_eq!(s.text_height("zz"), None);
        // The first character of the body, and a point in the title.
        let bottom = s.text_height("short").unwrap() - PAD - 2.0;
        assert_eq!(s.text_index_at("short", PAD + 1.0, bottom), Some(Some(0)));
        assert_eq!(s.text_index_at("short", PAD + 1.0, PAD + 1.0), Some(None));
        assert_eq!(s.text_index_at("zz", 0.0, 0.0), None);
    }

    #[test]
    fn theme_font_drops_layouts() {
        let mut s = Scene::default();
        s.put_node(Node { markup: "word ".repeat(60), ..node("a", 0.0, 0.0) });
        let small = s.text_height("a").unwrap();
        s.set_theme(Theme { font: "Sans 20".into(), ..Theme::default() });
        assert!(s.slots[0].text.is_none());
        assert!(s.text_height("a").unwrap() > small * 1.5);
    }
}
