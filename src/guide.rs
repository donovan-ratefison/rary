//! The guide of a demo film: a mouse pointer, a click ripple, a frame on the target, key caps
//! and a subtitle. The module draws it above all, and it takes no clicks. `part_box` gives the
//! canvas box of a part of the last frame, the target of a pointer. A child module of
//! `render`: it uses its private helpers.

use super::*;
use panel::{scaled, Spot};

/// The guide (see docs/module-api.md, "Guide"). The points and the boxes are canvas pixels.
#[derive(Clone, PartialEq, Debug, Default)]
pub struct Guide {
    /// The tip of the pointer and its press: 0 up, 1 down.
    pub pointer: Option<(f64, f64, f64)>,
    /// The center of the click ripple and its phase, 0 to 1.
    pub ripple: Option<(f64, f64, f64)>,
    /// The target box [X0 Y0 X1 Y1] and its opacity.
    pub frame: Option<([f64; 4], f64)>,
    /// The subtitle. Empty: no subtitle.
    pub text: String,
    /// The key caps at the left of the subtitle.
    pub keys: Vec<String>,
    /// The press of the key caps: 0 up, 1 down.
    pub key_press: f64,
    /// Logical pixels from the canvas bottom to the bottom of the subtitle.
    pub bottom: f64,
    /// The progress of the film: the step, the step count (1 <= step <= count), the pause and
    /// the hint. It shows in a foot line and a bar in the subtitle pill.
    pub progress: Option<(i64, i64, bool, String)>,
}

/// A part of the last frame for `Scene::part_box`.
pub enum Target {
    /// The toolbar button with this key.
    Toolbar(String),
    /// The popover button with this key.
    Popover(String),
    /// A part of the panel.
    Panel(Spot),
}

// Sizes in logical pixels.
/// The arrow of the pointer, its tip at 0, 0.
const ARROW: [(f64, f64); 7] = [(0.0, 0.0), (0.0, 20.8), (5.2, 16.3), (8.5, 23.4), (11.4, 22.1), (8.2, 15.1), (14.7, 15.1)];
const ARROW_INK: u32 = 0x1f2328;
const ARROW_LINE: f64 = 1.25;
/// The pointer gets this much smaller at a full press.
const PRESS_SHRINK: f64 = 0.15;
const PRESS_DOT: f64 = 6.0;
const RIPPLE_FROM: f64 = 6.0;
const RIPPLE_TO: f64 = 30.0;
const FRAME_PAD: f64 = 6.0;
const FRAME_RADIUS: f64 = 8.0;
const FRAME_LINE: f64 = 2.0;
const FRAME_HALO: f64 = 7.0;
const PILL_PAD_X: f64 = 18.0;
const PILL_PAD_Y: f64 = 10.0;
const PILL_RADIUS: f64 = 18.0;
/// The widest subtitle, a part of the canvas width.
const PILL_MAX: f64 = 0.7;
/// The size of the subtitle text and of the key text, times the size of the theme font.
const TEXT_K: f64 = 1.5;
const CAP_K: f64 = 1.25;
const CAP_H: f64 = 28.0;
const CAP_PAD: f64 = 9.0;
const CAP_RADIUS: f64 = 5.0;
/// The bottom side of a key cap that shows when the key is up.
const CAP_DEPTH: f64 = 3.0;
const CAP_GAP: f64 = 6.0;
const CAPS_TEXT_GAP: f64 = 14.0;
/// The size of the foot text, times the size of the subtitle text.
const FOOT_K: f64 = 0.8;
/// The gap between the text and the foot.
const FOOT_TOP: f64 = 6.0;
/// The play or pause glyph, a square about as high as the digits of the foot.
const GLYPH: f64 = 11.0;
const FOOT_GAP: f64 = 8.0;
const HINT_GAP: f64 = 14.0;
/// The progress bar: its gap below the foot, its height and its gap to the pill bottom.
const BAR_GAP: f64 = 8.0;
const BAR_H: f64 = 3.0;
const BAR_PAD: f64 = 8.0;
/// The border of the pill in pause.
const PAUSE_LINE: f64 = 1.5;

impl Scene {
    /// The canvas box [X0 Y0 X1 Y1] of the part TARGET in the last frame, or None when the
    /// last frame did not draw it (or before the first frame).
    pub fn part_box(&self, target: Target) -> Option<[f64; 4]> {
        let b = match target {
            Target::Toolbar(k) => self.toolbar_button(&k)?,
            Target::Popover(k) => self.popover_map.as_ref()?.buttons.iter().find(|b| b.0 == k)?.1,
            Target::Panel(spot) => self.panel_part(spot)?,
        };
        let v = self.last_view()?;
        let px = |w: f64, o: f64| (w - o) * v.zoom;
        Some([px(b[0], v.x), px(b[1], v.y), px(b[2], v.x), px(b[3], v.y)])
    }

    /// Draws the guide in pixels: the frame, the subtitle, the ripple, then the pointer. CR has
    /// the identity matrix.
    pub(super) fn draw_guide(&mut self, cr: &Context, width: f64, height: f64) -> Result<(), cairo::Error> {
        let Some(g) = self.guide.clone() else { return Ok(()) };
        let (s, accent) = (self.pixel_scale, self.theme.selection);
        let tau = std::f64::consts::TAU;
        if let Some(([x0, y0, x1, y1], a)) = g.frame.filter(|f| f.1 > 0.0) {
            let p = FRAME_PAD * s;
            rounded(cr, x0 - p, y0 - p, x1 - x0 + 2.0 * p, y1 - y0 + 2.0 * p, FRAME_RADIUS * s);
            rgba(cr, accent, 0.18 * a);
            cr.set_line_width(FRAME_HALO * s);
            cr.stroke_preserve()?;
            rgba(cr, accent, a);
            cr.set_line_width(FRAME_LINE * s);
            cr.stroke()?;
        }
        self.draw_subtitle(cr, &g, width, height)?;
        if let Some((x, y, phase)) = g.ripple.filter(|r| r.2 < 1.0) {
            let f = 1.0 - phase;
            cr.new_path();
            cr.arc(x, y, (RIPPLE_FROM + (RIPPLE_TO - RIPPLE_FROM) * phase) * s, 0.0, tau);
            rgba(cr, accent, 0.14 * f);
            cr.fill_preserve()?;
            // A ring of the background color below the accent ring: it shows on a button
            // of the accent color too.
            rgba(cr, self.theme.background, 0.8 * f);
            cr.set_line_width(2.0 * FRAME_LINE * s);
            cr.stroke_preserve()?;
            rgba(cr, accent, 0.9 * f);
            cr.set_line_width(FRAME_LINE * s);
            cr.stroke()?;
        }
        if let Some((x, y, press)) = g.pointer {
            if press > 0.0 {
                cr.new_path();
                cr.arc(x, y, PRESS_DOT * s, 0.0, tau);
                rgba(cr, accent, 0.4 * press);
                cr.fill()?;
            }
            // The press makes the arrow smaller around its tip.
            let k = s * (1.0 - PRESS_SHRINK * press);
            let arrow = |dx: f64, dy: f64| {
                cr.new_path();
                for &(ax, ay) in &ARROW {
                    cr.line_to(x + dx + ax * k, y + dy + ay * k);
                }
                cr.close_path();
            };
            // A soft shadow: copies down and to the right, fainter as they go farther.
            for (d, a) in [(1.0, 0.12), (2.0, 0.08), (3.0, 0.05)] {
                arrow(0.5 * d * s, d * s);
                rgba(cr, 0x000000, a);
                cr.fill()?;
            }
            arrow(0.0, 0.0);
            rgb(cr, 0xffffff);
            cr.fill_preserve()?;
            rgb(cr, ARROW_INK);
            cr.set_line_width(ARROW_LINE * s);
            cr.set_line_join(cairo::LineJoin::Round);
            cr.stroke()?;
        }
        Ok(())
    }

    /// Draws the subtitle pill at the bottom center: the key caps, then the text. With a
    /// progress, a foot line below them (the play or pause glyph, STEP / COUNT, the hint) and a
    /// thin bar along the bottom edge.
    fn draw_subtitle(&mut self, cr: &Context, g: &Guide, width: f64, height: f64) -> Result<(), cairo::Error> {
        if g.text.is_empty() && g.keys.is_empty() && g.progress.is_none() {
            return Ok(());
        }
        let (s, t) = (self.pixel_scale, self.theme.clone());
        let family = |name: &str, k: f64| {
            let mut f = self.font.clone();
            f.set_family(name);
            scaled(&f, k)
        };
        let caps: Vec<(pango::Layout, f64, f64)> = g
            .keys
            .iter()
            .map(|key| {
                let l = new_layout(&self.pango, &family("Monospace", CAP_K), 400.0);
                l.set_text(key);
                let (lw, lh) = (units(l.size().0), units(l.size().1));
                (l, lw, lh)
            })
            .collect();
        let cap_w = |lw: f64| (lw + 2.0 * CAP_PAD).round().max(CAP_H);
        let caps_w: f64 = caps.iter().map(|c| cap_w(c.1) + CAP_GAP).sum::<f64>() - if caps.is_empty() { 0.0 } else { CAP_GAP };
        let lead = if caps.is_empty() || g.text.is_empty() { caps_w } else { caps_w + CAPS_TEXT_GAP };
        let max = (width / s * PILL_MAX).floor();
        let text = (!g.text.is_empty()).then(|| {
            let l = new_layout(&self.pango, &family("Sans", TEXT_K), (max - 2.0 * PILL_PAD_X - lead).max(40.0));
            l.set_wrap(pango::WrapMode::WordChar);
            l.set_text(&g.text);
            l
        });
        let (tw, th) = text.as_ref().map_or((0.0, 0.0), |l| (units(l.size().0), units(l.size().1)));
        let inner = th.max(if caps.is_empty() { 0.0 } else { CAP_H + CAP_DEPTH });
        // The foot: STEP / COUNT and the hint on one line (an ellipsis cuts a long hint), its
        // width and its height.
        let foot = g.progress.as_ref().map(|(step, count, paused, hint)| {
            let font = family("Sans", TEXT_K * FOOT_K);
            let n = new_layout(&self.pango, &font, 400.0);
            n.set_text(&format!("{step} / {count}"));
            let (nw, fh) = (units(n.size().0), units(n.size().1));
            let room = max - 2.0 * PILL_PAD_X - GLYPH - FOOT_GAP - nw - HINT_GAP;
            let hint = (!hint.is_empty() && room >= 40.0).then(|| {
                let l = new_layout(&self.pango, &font, room);
                l.set_ellipsize(pango::EllipsizeMode::End);
                l.set_text(hint);
                l
            });
            let hw = hint.as_ref().map_or(0.0, |l| HINT_GAP + units(l.size().0));
            (n, nw, hint, GLYPH + FOOT_GAP + nw + hw, fh, *paused)
        });
        // The top part (caps and text) in logical pixels, then the foot and the bar below it.
        let top = 2.0 * PILL_PAD_Y + inner;
        let (foot_w, foot_y, ph) = match &foot {
            None => (0.0, 0.0, top),
            Some(f) => {
                let y = if inner > 0.0 { PILL_PAD_Y + inner + FOOT_TOP } else { PILL_PAD_Y };
                (f.3, y, y + f.4 + BAR_GAP + BAR_H + BAR_PAD)
            }
        };
        let (pw, ph) = ((2.0 * PILL_PAD_X + (lead + tw).max(foot_w)).ceil(), ph.ceil());
        let (w, h) = ((pw * s).round(), (ph * s).round());
        let (x, y) = (((width - w) / 2.0).round(), (height - (g.bottom + ph) * s).round());
        let r = (PILL_RADIUS.min(ph / 2.0) * s).round();
        let frame = self.frame;
        self.halo(r, 0)?.draw(cr, [x, y, x + w, y + h], frame, 1.0)?;
        let lw = s.round().max(1.0);
        // In pause, the border of the pill takes the accent color.
        let (edge, ew) = if foot.as_ref().is_some_and(|f| f.5) { (t.selection, PAUSE_LINE * s) } else { (t.border, lw) };
        rounded(cr, x + ew / 2.0, y + ew / 2.0, w - ew, h - ew, r - ew / 2.0);
        rgba(cr, t.background, 0.92);
        cr.fill_preserve()?;
        rgb(cr, edge);
        cr.set_line_width(ew);
        cr.stroke()?;
        let dark = tone::dark(t.background);
        let (cap_fill, cap_side) = (mix(t.fill, t.title, if dark { 0.12 } else { 0.0 }), mix(t.border, t.title, if dark { 0.1 } else { 0.25 }));
        let press = g.key_press.clamp(0.0, 1.0);
        let mut cx = x + PILL_PAD_X * s;
        let cy = y + ((top - CAP_H - CAP_DEPTH) / 2.0).round() * s;
        for (l, lw_, lh) in &caps {
            let cw = cap_w(*lw_);
            // The side of the cap below it, then its top, lower when the key is down.
            rounded(cr, cx, cy + CAP_DEPTH * s, cw * s, CAP_H * s, CAP_RADIUS * s);
            rgb(cr, cap_side);
            cr.fill()?;
            let top = cy + (CAP_DEPTH * press * s).round();
            rounded(cr, cx + lw / 2.0, top + lw / 2.0, cw * s - lw, CAP_H * s - lw, CAP_RADIUS * s - lw / 2.0);
            rgb(cr, cap_fill);
            cr.fill_preserve()?;
            rgb(cr, cap_side);
            cr.set_line_width(lw);
            cr.stroke()?;
            text_origin(cr, s, cx + ((cw - lw_) / 2.0).round() * s, top + ((CAP_H - lh) / 2.0).round() * s);
            rgb(cr, t.title);
            pangocairo::functions::show_layout(cr, l);
            cr.identity_matrix();
            cx += (cw + CAP_GAP) * s;
        }
        if let Some(l) = text {
            text_origin(cr, s, x + (PILL_PAD_X + lead) * s, y + ((top - th) / 2.0).round() * s);
            rgb(cr, t.title);
            pangocairo::functions::show_layout(cr, &l);
            cr.identity_matrix();
        }
        let Some((n, nw, hint, _, _, paused)) = foot else { return Ok(()) };
        let (x0, x1) = (x + PILL_PAD_X * s, x + w - PILL_PAD_X * s);
        let fy = y + foot_y * s;
        // The glyph of the gesture that the space key does: two bars to pause a film that
        // plays, a triangle to play a film in pause.
        // It stands on the baseline of the step text, as high as its digits.
        let gs = (GLYPH * s).round();
        let gy = fy + (units(n.baseline()) * s).round() - gs;
        cr.new_path();
        if paused {
            cr.move_to(x0, gy);
            cr.line_to(x0 + (gs * 0.9).round(), gy + gs / 2.0);
            cr.line_to(x0, gy + gs);
            cr.close_path();
        } else {
            let bw = (gs * 0.34).round().max(1.0);
            cr.rectangle(x0 + (gs * 0.08).round(), gy, bw, gs);
            cr.rectangle(x0 + gs - (gs * 0.08).round() - bw, gy, bw, gs);
        }
        rgb(cr, t.title);
        cr.fill()?;
        let nx = x0 + (GLYPH + FOOT_GAP) * s;
        text_origin(cr, s, nx, fy);
        pangocairo::functions::show_layout(cr, &n);
        cr.identity_matrix();
        if let Some(l) = hint {
            text_origin(cr, s, nx + (nw + HINT_GAP) * s, fy);
            rgb(cr, t.text);
            pangocairo::functions::show_layout(cr, &l);
            cr.identity_matrix();
        }
        // The bar: a rail in the ink at 10 %, filled in the accent color on STEP / COUNT of its
        // width, with round ends.
        let k = g.progress.as_ref().map_or(0.0, |p| p.0 as f64 / p.1 as f64);
        let bh = (BAR_H * s).round().max(1.0);
        let by = y + h - (BAR_PAD * s).round() - bh / 2.0;
        cr.set_line_width(bh);
        cr.set_line_cap(cairo::LineCap::Round);
        let (a, b) = (x0 + bh / 2.0, x1 - bh / 2.0);
        for (end, ink, alpha) in [(b, t.title, 0.1), (a + (b - a) * k, t.selection, 1.0)] {
            cr.move_to(a, by);
            cr.line_to(end, by);
            rgba(cr, ink, alpha);
            cr.stroke()?;
        }
        cr.set_line_cap(cairo::LineCap::Butt);
        Ok(())
    }
}
