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

struct Slot {
    node: Node,
    /// Title and body layouts, made lazily at zoom 1.
    layouts: Option<(pango::Layout, pango::Layout)>,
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
    /// Number of nodes drawn (not culled) in the last frame.
    pub drawn: usize,
    pango: pango::Context,
}

const PAD: f64 = 10.0;
const RADIUS: f64 = 8.0;
/// Radius of the link port, in world units.
const PORT: f64 = 6.0;
/// Side of the resize handle, in world units.
const HANDLE: f64 = 12.0;
/// Space between a frame and its title, in world units.
const GAP: f64 = 4.0;

fn rgb(cr: &Context, c: u32) {
    let f = |s: u32| ((c >> s) & 0xff) as f64 / 255.0;
    cr.set_source_rgb(f(16), f(8), f(0));
}

fn rgba(cr: &Context, c: u32, a: f64) {
    let f = |s: u32| ((c >> s) & 0xff) as f64 / 255.0;
    cr.set_source_rgba(f(16), f(8), f(0), a);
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

/// Bezier control points of an edge: right side of A to left side of B.
fn curve(a: &Node, b: &Node) -> [(f64, f64); 4] {
    let (x0, y0) = (a.x + a.w, a.y + a.h / 2.0);
    let (x3, y3) = (b.x, b.y + b.h / 2.0);
    let dx = ((x3 - x0).abs() / 2.0).max(40.0);
    [(x0, y0), (x0 + dx, y0), (x3 - dx, y3), (x3, y3)]
}

fn bezier(p: &[(f64, f64); 4], t: f64) -> (f64, f64) {
    let u = 1.0 - t;
    let (a, b, c, d) = (u * u * u, 3.0 * u * u * t, 3.0 * u * t * t, t * t * t);
    (a * p[0].0 + b * p[1].0 + c * p[2].0 + d * p[3].0, a * p[0].1 + b * p[1].1 + c * p[2].1 + d * p[3].1)
}

/// Distance from point P to the segment A B.
fn segment_distance(p: (f64, f64), a: (f64, f64), b: (f64, f64)) -> f64 {
    let (dx, dy) = (b.0 - a.0, b.1 - a.1);
    let len2 = dx * dx + dy * dy;
    let t = if len2 > 0.0 { (((p.0 - a.0) * dx + (p.1 - a.1) * dy) / len2).clamp(0.0, 1.0) } else { 0.0 };
    ((p.0 - a.0 - t * dx).powi(2) + (p.1 - a.1 - t * dy).powi(2)).sqrt()
}

fn inside(px: f64, py: f64, x: f64, y: f64, w: f64, h: f64) -> bool {
    x <= px && px <= x + w && y <= py && py <= y + h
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
                let layouts = old.remove(&node.id).filter(|s| s.node.same_text(&node)).and_then(|s| s.layouts);
                Slot { node, layouts }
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
                    slot.layouts = None;
                }
                slot.node = node;
            }
            None => {
                self.index.insert(node.id.clone(), self.slots.len());
                self.slots.push(Slot { node, layouts: None });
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
                s.layouts = None;
            }
        }
        self.theme = theme;
    }

    /// Font size in points, for the text culling.
    fn font_points(&self) -> f64 {
        match self.font.size() {
            0 => 10.0,
            s => units(s),
        }
    }

    fn layout(&self, font: &pango::FontDescription, width: f64) -> pango::Layout {
        let l = pango::Layout::new(&self.pango);
        l.set_font_description(Some(font));
        l.set_width((width.max(1.0) * pango::SCALE as f64) as i32);
        l
    }

    /// Width available for the text of a node.
    fn inner_width(n: &Node) -> f64 {
        if n.kind == NodeKind::Frame { n.w } else { n.w - 2.0 * PAD }
    }

    /// Height of the title of node I in world units, 0 without a title.
    fn title_height(&mut self, i: usize) -> f64 {
        if self.slots[i].node.title.is_empty() { 0.0 } else { units(self.layouts(i).0.size().1) }
    }

    fn layouts(&mut self, i: usize) -> &(pango::Layout, pango::Layout) {
        if self.slots[i].layouts.is_none() {
            let n = &self.slots[i].node;
            let inner_w = Self::inner_width(n);
            let title = self.layout(&self.bold, inner_w);
            title.set_ellipsize(pango::EllipsizeMode::End);
            title.set_single_paragraph_mode(true);
            title.set_text(&n.title);
            let body = self.layout(&self.font, inner_w);
            body.set_wrap(pango::WrapMode::WordChar);
            let title_h = if n.title.is_empty() { 0.0 } else { units(title.size().1) };
            let inner_h = n.h - 2.0 * PAD - title_h;
            body.set_height(((inner_h * pango::SCALE as f64) as i32).max(1));
            body.set_ellipsize(pango::EllipsizeMode::End);
            set_body(&body, &n.markup);
            self.slots[i].layouts = Some((title, body));
        }
        self.slots[i].layouts.as_ref().unwrap()
    }

    /// Height in world units that node ID needs to show all its title and body.
    pub fn text_height(&mut self, id: &str) -> Option<f64> {
        let i = *self.index.get(id)?;
        let title_h = self.title_height(i);
        let n = &self.slots[i].node;
        let body_h = if n.markup.is_empty() {
            0.0
        } else {
            let body = self.layout(&self.font, Self::inner_width(n));
            body.set_wrap(pango::WrapMode::WordChar);
            set_body(&body, &n.markup);
            units(body.size().1)
        };
        Some(2.0 * PAD + title_h + body_h)
    }

    /// Character index in the body text under the world point X, Y.
    /// The outer None means an unknown ID, the inner None means no body text there.
    pub fn text_index_at(&mut self, id: &str, x: f64, y: f64) -> Option<Option<usize>> {
        let i = *self.index.get(id)?;
        let n = self.slots[i].node.clone();
        if n.kind == NodeKind::Frame || !inside(x, y, n.x, n.y, n.w, n.h) {
            return Some(None);
        }
        let top = n.y + PAD + self.title_height(i);
        let body = &self.layouts(i).1;
        let s = pango::SCALE as f64;
        let (hit, byte, _) = body.xy_to_index(((x - n.x - PAD) * s) as i32, ((y - top) * s) as i32);
        if !hit {
            return Some(None);
        }
        let text = body.text();
        Some(text.as_str().get(..byte as usize).map(|t| t.chars().count()))
    }

    /// The top element at the world point X, Y as (TYPE, ID, PART), or None.
    pub fn hit(&mut self, x: f64, y: f64, tol: f64) -> Option<(&'static str, String, &'static str)> {
        for i in (0..self.slots.len()).rev() {
            let n = &self.slots[i].node;
            let (nx, ny, w, h) = (n.x, n.y, n.w, n.h);
            if self.selected_nodes.contains(&n.id) {
                if ((x - nx - w).powi(2) + (y - ny - h / 2.0).powi(2)).sqrt() <= PORT + tol {
                    return Some(("node", n.id.clone(), "port"));
                }
                if inside(x, y, nx + w - HANDLE, ny + h - HANDLE, HANDLE, HANDLE) {
                    return Some(("node", n.id.clone(), "resize"));
                }
            }
            let on = if n.kind == NodeKind::Frame {
                let border = inside(x, y, nx - tol, ny - tol, w + 2.0 * tol, h + 2.0 * tol)
                    && !inside(x, y, nx + tol, ny + tol, w - 2.0 * tol, h - 2.0 * tol);
                border || {
                    let th = self.title_height(i);
                    let tw = units(self.layouts(i).0.size().0);
                    th > 0.0 && inside(x, y, nx, ny - th - GAP, tw, th + GAP)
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
            let p = curve(a, b);
            let mut prev = p[0];
            for k in 1..=32 {
                let q = bezier(&p, k as f64 / 32.0);
                let d = segment_distance((x, y), prev, q);
                if d <= tol && best.is_none_or(|(bd, _)| d < bd) {
                    best = Some((d, e));
                }
                prev = q;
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
        let t = self.theme.clone();
        rgb(cr, t.background);
        cr.paint()?;
        cr.translate(-view.x * z, -view.y * z);
        cr.scale(z, z);
        // Visible world rectangle.
        let (vx0, vy0, vx1, vy1) = (view.x, view.y, view.x + width / z, view.y + height / z);
        let outside = |x0: f64, y0: f64, x1: f64, y1: f64| x1 < vx0 || x0 > vx1 || y1 < vy0 || y0 > vy1;
        let points = self.font_points();
        let draw_title = points * z >= 4.0;
        let draw_body = points * z >= 5.0;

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
        let head = 8.0 / z;
        for sel in [false, true] {
            for dashed in [false, true] {
                let group = || visible.iter().filter(|(_, e, s)| *s == sel && (e.kind == EdgeKind::Dashed) == dashed);
                for (p, _, _) in group() {
                    cr.move_to(p[0].0, p[0].1);
                    cr.curve_to(p[1].0, p[1].1, p[2].0, p[2].1, p[3].0, p[3].1);
                }
                rgb(cr, if sel { t.selection } else { t.edge });
                cr.set_line_width((if sel { 2.5 } else { 1.5 }) / z);
                let dash: &[f64] = if dashed { &[6.0 / z, 4.0 / z] } else { &[] };
                cr.set_dash(dash, 0.0);
                cr.stroke()?;
                for (p, _, _) in group().filter(|(_, e, _)| e.kind == EdgeKind::Arrow) {
                    let (x3, y3) = p[3];
                    cr.move_to(x3, y3);
                    cr.line_to(x3 - head, y3 - head / 2.0);
                    cr.line_to(x3 - head, y3 + head / 2.0);
                    cr.close_path();
                }
                cr.fill()?;
            }
        }
        cr.set_dash(&[], 0.0);
        if draw_title {
            // ponytail: label layouts are made each frame, cache them like node layouts if boards get many labels.
            for (p, e, _) in visible.iter().filter(|(_, e, _)| !e.label.is_empty()) {
                let l = self.layout(&self.font, 200.0);
                l.set_ellipsize(pango::EllipsizeMode::End);
                l.set_single_paragraph_mode(true);
                l.set_text(&e.label);
                let (lw, lh) = (units(l.size().0), units(l.size().1));
                let (mx, my) = bezier(p, 0.5);
                rgb(cr, t.background);
                cr.rectangle(mx - lw / 2.0 - 2.0, my - lh / 2.0, lw + 4.0, lh);
                cr.fill()?;
                rgb(cr, t.text);
                cr.move_to(mx - lw / 2.0, my - lh / 2.0);
                pangocairo::functions::show_layout(cr, &l);
            }
        }

        self.drawn = 0;
        for i in 0..self.slots.len() {
            let nd = &self.slots[i].node;
            let (x, y, w, h, kind) = (nd.x, nd.y, nd.w, nd.h, nd.kind);
            // A frame title is above the frame.
            let top = if kind == NodeKind::Frame { y - 3.0 * PAD } else { y };
            if outside(x, top, x + w, y + h) {
                continue;
            }
            self.drawn += 1;
            let selected = self.selected_nodes.contains(&nd.id);
            let fill = nd.color.unwrap_or(t.fill);
            let r = RADIUS.min(w / 2.0).min(h / 2.0);
            cr.new_sub_path();
            cr.arc(x + w - r, y + r, r, -90f64.to_radians(), 0.0);
            cr.arc(x + w - r, y + h - r, r, 0.0, 90f64.to_radians());
            cr.arc(x + r, y + h - r, r, 90f64.to_radians(), 180f64.to_radians());
            cr.arc(x + r, y + r, r, 180f64.to_radians(), 270f64.to_radians());
            cr.close_path();
            if kind == NodeKind::Card {
                rgb(cr, fill);
                cr.fill_preserve()?;
            }
            if selected {
                rgb(cr, t.selection);
                cr.set_line_width(2.0 / z);
                cr.stroke()?;
            } else if kind == NodeKind::Text {
                cr.new_path();
            } else {
                rgb(cr, t.border);
                cr.set_line_width((if kind == NodeKind::Frame { 1.5 } else { 1.0 }) / z);
                cr.stroke()?;
            }

            if draw_title {
                let title_h = self.title_height(i);
                let (title, body) = self.layouts(i);
                if kind == NodeKind::Frame {
                    if title_h > 0.0 {
                        rgb(cr, if selected { t.selection } else { t.title });
                        cr.move_to(x, y - title_h - GAP);
                        pangocairo::functions::show_layout(cr, title);
                    }
                } else {
                    cr.save()?;
                    cr.rectangle(x, y, w, h);
                    cr.clip();
                    if title_h > 0.0 {
                        rgb(cr, t.title);
                        cr.move_to(x + PAD, y + PAD);
                        pangocairo::functions::show_layout(cr, title);
                    }
                    if draw_body {
                        rgb(cr, t.text);
                        cr.move_to(x + PAD, y + PAD + title_h);
                        pangocairo::functions::show_layout(cr, body);
                    }
                    cr.restore()?;
                }
            }

            if selected {
                rgb(cr, t.selection);
                cr.rectangle(x + w - HANDLE, y + h - HANDLE, HANDLE, HANDLE);
                cr.fill()?;
                cr.arc(x + w, y + h / 2.0, PORT, 0.0, std::f64::consts::TAU);
                cr.fill_preserve()?;
                rgb(cr, t.background);
                cr.set_line_width(1.5 / z);
                cr.stroke()?;
            }
        }

        if let Some([x, y, w, h]) = self.overlay_rect {
            cr.rectangle(x, y, w, h);
            rgba(cr, t.selection, 0.12);
            cr.fill_preserve()?;
            rgb(cr, t.selection);
            cr.set_line_width(1.0 / z);
            cr.stroke()?;
        }
        if let Some([x0, y0, x1, y1]) = self.overlay_line {
            cr.move_to(x0, y0);
            cr.line_to(x1, y1);
            rgb(cr, t.selection);
            cr.set_line_width(1.5 / z);
            cr.stroke()?;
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

    #[test]
    fn node_and_background_colors() {
        let mut scene = Scene::default();
        let n = Node { w: 160.0, h: 160.0, color: Some(0xaabbcc), ..node("a", 20.0, 20.0) };
        scene.set_nodes(vec![n]).unwrap();
        let mut px = vec![0u32; 200 * 200];
        unsafe { scene.render(px.as_mut_ptr(), 200, 200, View { x: 0.0, y: 0.0, zoom: 1.0 }) }.unwrap();
        assert_eq!(px[150 * 200 + 100], 0xffaabbcc);
        assert_eq!(px[5 * 200 + 5], 0xfff6f7f9);
        assert_eq!(scene.drawn, 1);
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
        let mut px = vec![0u32; 200 * 100];
        unsafe { s.render(px.as_mut_ptr(), 200, 100, View { x: 0.0, y: 0.0, zoom: 1.0 }) }.unwrap();
        // Inside the resize handle at the bottom right corner.
        assert_eq!(px[45 * 200 + 95], 0xff2563eb);
        assert_eq!(s.hit(100.0, 25.0, 1.0), Some(("node", "a".into(), "port")));
        assert_eq!(s.hit(95.0, 45.0, 1.0), Some(("node", "a".into(), "resize")));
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
    fn invalid_markup_shows_as_text() {
        let mut s = Scene::default();
        s.put_node(Node { markup: "<b>bold</b> a".into(), ..node("ok", 0.0, 0.0) });
        s.put_node(Node { markup: "a < b & <i>c".into(), ..node("bad", 0.0, 0.0) });
        let ok = s.index["ok"];
        let bad = s.index["bad"];
        assert_eq!(s.layouts(ok).1.text().as_str(), "bold a");
        assert_eq!(s.layouts(bad).1.text().as_str(), "a < b & <i>c");
    }

    #[test]
    fn text_height_and_index() {
        let mut s = Scene::default();
        let words = "word ".repeat(60);
        s.put_node(Node { markup: words.clone(), ..node("long", 0.0, 0.0) });
        s.put_node(Node { markup: "x".into(), ..node("short", 0.0, 0.0) });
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
        assert!(s.slots[0].layouts.is_none());
        assert!(s.text_height("a").unwrap() > small * 1.5);
    }
}
