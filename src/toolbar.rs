//! The toolbar: a pill of icon buttons at a fixed place on the canvas, with a tip for the
//! hovered button, badges and progress rings. A child module of `render`: it uses its
//! private helpers.

use super::*;

/// Sizes in logical pixels: the space from the canvas side to the bar, from the bar side to
/// a button, a button, an icon, an icon in a progress ring, the gap between two buttons, the
/// slot of a separator and the length of its line.
const TB_MARGIN: f64 = 8.0;
const TB_PAD: f64 = 4.0;
const TB_BUTTON: f64 = 36.0;
const TB_ICON: f64 = 20.0;
const TB_RING_ICON: f64 = 16.0;
const TB_GAP: f64 = 2.0;
const TB_SEP: f64 = 9.0;
const TB_SEP_LINE: f64 = 20.0;
/// Progress ring: radius and width, in logical pixels.
const RING_R: f64 = 15.0;
const RING_W: f64 = 2.5;
/// Badge: height in logical pixels and font size in points.
const BADGE_H: f64 = 16.0;
const BADGE_PT: f64 = 7.5;
/// Tip: space to the bar, padding, corner radius and maximum text width, in logical pixels.
const TIP_GAP: f64 = 8.0;
const TIP_PAD_X: f64 = 10.0;
const TIP_PAD_Y: f64 = 6.0;
const TIP_RADIUS: f64 = 8.0;
const TIP_W: f64 = 320.0;

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum ButtonState {
    Normal,
    /// Pressed: a light fill in the selection color.
    On,
    /// Gray and not hit as a button.
    Off,
}

pub struct ToolButton {
    /// Empty for a separator.
    pub key: String,
    /// None when there is no icon file or the file cannot be read.
    pub icon: Option<Rc<Image>>,
    /// Text of the tip when the pointer is on the button. Empty: no tip.
    pub tip: String,
    pub state: ButtonState,
    /// Short text in a pill at the top right of the button. Empty: no badge.
    pub badge: String,
    /// A ring around the icon, 0 to 1, or None.
    pub progress: Option<f64>,
}

pub struct Toolbar {
    /// The part of the free space at the left and at the top of the bar: 0, 0.5 or 1.
    pub anchor: (f64, f64),
    /// True for a column of buttons (a bar at the left or right side).
    pub vertical: bool,
    pub buttons: Vec<ToolButton>,
}

impl Toolbar {
    /// The anchor and the direction of the place NAME, or None for an unknown name.
    pub fn place(name: &str) -> Option<((f64, f64), bool)> {
        Some(match name {
            "top-left" => ((0.0, 0.0), false),
            "top-right" => ((1.0, 0.0), false),
            "bottom-left" => ((0.0, 1.0), false),
            "bottom-right" => ((1.0, 1.0), false),
            "top" => ((0.5, 0.0), false),
            "bottom" => ((0.5, 1.0), false),
            "left" => ((0.0, 0.5), true),
            "right" => ((1.0, 0.5), true),
            _ => return None,
        })
    }
}

/// The toolbar of the last frame in world units: the bar and the active buttons. Each box is
/// [X0 Y0 X1 Y1].
pub(super) struct ToolbarMap {
    bar: [f64; 4],
    buttons: Vec<(String, [f64; 4])>,
}

/// Fills the layers of SHADOW around the rounded box [X Y W H] with corner radius R. S is the
/// pixel scale. The box must be filled after this: the layers also fill its inside.
fn shadow(cr: &Context, [x, y, w, h]: [f64; 4], r: f64, s: f64, dark: bool) -> Result<(), cairo::Error> {
    let k = if dark { 3.0 } else { 1.0 };
    for &(dy, spread, a) in &SHADOW {
        let (d, sp) = (dy * s, spread * s);
        rounded(cr, x - sp, y - sp + d, w + 2.0 * sp, h + 2.0 * sp, r + sp);
        rgba(cr, 0x000000, a * k);
        cr.fill()?;
    }
    Ok(())
}

/// A rounded card [X Y W H] with radius R in the look of the popover: a shadow, the node fill
/// and a thin border. LW is the border width in pixels.
fn panel(cr: &Context, t: &Theme, b: [f64; 4], r: f64, s: f64, lw: f64) -> Result<(), cairo::Error> {
    let [x, y, w, h] = b;
    shadow(cr, b, r, s, tone::dark(t.background))?;
    rounded(cr, x + lw / 2.0, y + lw / 2.0, w - lw, h - lw, r - lw / 2.0);
    rgb(cr, t.fill);
    cr.fill_preserve()?;
    rgba(cr, t.border, 0.6);
    cr.set_line_width(lw);
    cr.stroke()
}

impl Scene {
    /// The toolbar of the last frame at the world point X, Y: Some(KEY) on an active button,
    /// Some("") on the rest of the bar (a button "off" included), or None.
    pub fn toolbar_hit(&self, x: f64, y: f64) -> Option<String> {
        let m = self.toolbar_map.as_ref()?;
        let on = |[x0, y0, x1, y1]: [f64; 4]| x0 <= x && x <= x1 && y0 <= y && y <= y1;
        if !on(m.bar) {
            return None;
        }
        Some(m.buttons.iter().find(|b| on(b.1)).map_or("", |b| &b.0).to_string())
    }

    /// Draws the toolbar and the tip of the hovered button in pixels. CR has the identity matrix.
    pub(super) fn draw_toolbar(&mut self, cr: &Context, width: f64, height: f64, view: View) -> Result<(), cairo::Error> {
        self.toolbar_map = None;
        let Some(tb) = &self.toolbar else { return Ok(()) };
        if tb.buttons.is_empty() {
            return Ok(());
        }
        let (s, t, z) = (self.pixel_scale, &self.theme, view.zoom);
        let slot = |b: &ToolButton| if b.key.is_empty() { TB_SEP } else { TB_BUTTON };
        let long = 2.0 * TB_PAD + tb.buttons.iter().map(slot).sum::<f64>() + (tb.buttons.len() - 1) as f64 * TB_GAP;
        let cross = TB_BUTTON + 2.0 * TB_PAD;
        let (w, h) = if tb.vertical { (cross, long) } else { (long, cross) };
        let (w, h, m) = ((w * s).round(), (h * s).round(), TB_MARGIN * s);
        let x = (m + tb.anchor.0 * (width - 2.0 * m - w)).round();
        let y = (m + tb.anchor.1 * (height - 2.0 * m - h)).round();
        let (r, lw) = (w.min(h) / 2.0, s.round().max(1.0));
        panel(cr, t, [x, y, w, h], r, s, lw)?;
        let (bs, pad) = ((TB_BUTTON * s).round(), (TB_PAD * s).round());
        let world = |[x0, y0, x1, y1]: [f64; 4]| [x0 / z + view.x, y0 / z + view.y, x1 / z + view.x, y1 / z + view.y];
        let mut map = Vec::with_capacity(tb.buttons.len());
        let mut tip = None;
        let mut at = TB_PAD * s;
        for b in &tb.buttons {
            let len = slot(b) * s;
            if b.key.is_empty() {
                // A thin line across the bar in the middle of the slot.
                let (l, mid) = ((TB_SEP_LINE * s).round(), (at + len / 2.0 - lw / 2.0).round());
                if tb.vertical {
                    cr.rectangle(x + ((w - l) / 2.0).round(), y + mid, l, lw);
                } else {
                    cr.rectangle(x + mid, y + ((h - l) / 2.0).round(), lw, l);
                }
                rgb(cr, t.border);
                cr.fill()?;
                at += len + TB_GAP * s;
                continue;
            }
            let (bx, by) = if tb.vertical { (x + pad, (y + at).round()) } else { ((x + at).round(), y + pad) };
            at += len + TB_GAP * s;
            let hover = b.state != ButtonState::Off && self.toolbar_hover.as_deref() == Some(b.key.as_str());
            let fill = match (b.state, hover) {
                (ButtonState::On, false) => Some(mix(t.fill, t.selection, 0.16)),
                (ButtonState::On, true) => Some(mix(t.fill, t.selection, 0.26)),
                (_, true) => Some(mix(t.fill, t.title, 0.10)),
                _ => None,
            };
            if let Some(c) = fill {
                rounded(cr, bx, by, bs, bs, bs / 2.0);
                rgb(cr, c);
                cr.fill()?;
            }
            let ink = if b.state == ButtonState::Off { mix(t.fill, t.text, 0.35) } else { t.text };
            let (cx, cy) = (bx + bs / 2.0, by + bs / 2.0);
            if let Some(p) = b.progress {
                let top = -std::f64::consts::FRAC_PI_2;
                cr.set_line_width(RING_W * s);
                cr.new_path();
                cr.arc(cx, cy, RING_R * s, 0.0, 2.0 * std::f64::consts::PI);
                rgb(cr, mix(t.fill, t.text, 0.15));
                cr.stroke()?;
                if p > 0.0 {
                    cr.new_path();
                    cr.arc(cx, cy, RING_R * s, top, top + 2.0 * std::f64::consts::PI * p);
                    rgb(cr, if b.state == ButtonState::Off { ink } else { t.selection });
                    cr.set_line_cap(cairo::LineCap::Round);
                    cr.stroke()?;
                    cr.set_line_cap(cairo::LineCap::Butt);
                }
            }
            if let Some(image) = &b.icon {
                let icon = if b.progress.is_some() { TB_RING_ICON } else { TB_ICON };
                let o = ((TB_BUTTON - icon) / 2.0 * s).round();
                image::draw(cr, &NodeImage { image: image.clone(), tint: Some(ink), flip: false }, [bx + o, by + o, bs - 2.0 * o, bs - 2.0 * o])?;
            }
            if !b.badge.is_empty() {
                self.draw_badge(cr, &b.badge, bx + bs + TB_GAP * s, by - TB_GAP * s, lw)?;
            }
            let bbox = [bx, by, bx + bs, by + bs];
            if b.state != ButtonState::Off {
                map.push((b.key.clone(), world(bbox)));
            }
            if hover && !b.tip.is_empty() {
                tip = Some((b.tip.as_str(), bbox));
            }
        }
        if let Some((text, bbox)) = tip {
            self.draw_tip(cr, width, height, text, [x, y, x + w, y + h], bbox, tb)?;
        }
        self.toolbar_map = Some(ToolbarMap { bar: world([x, y, x + w, y + h]), buttons: map });
        Ok(())
    }

    /// A badge: the TEXT in a pill in the selection color, with its top right corner at X1, Y0.
    fn draw_badge(&self, cr: &Context, text: &str, x1: f64, y0: f64, lw: f64) -> Result<(), cairo::Error> {
        let (s, t) = (self.pixel_scale, &self.theme);
        let mut font = self.bold.clone();
        font.set_size((BADGE_PT * pango::SCALE as f64) as i32);
        let l = pango::Layout::new(&self.pango);
        l.set_font_description(Some(&font));
        l.set_text(text);
        let (tw, th) = (units(l.size().0) * s, units(l.size().1) * s);
        let bh = (BADGE_H * s).round();
        let bw = (tw + 8.0 * s).max(bh).round();
        let (x0, y0) = ((x1 - bw).round(), y0.round());
        // A ring in the bar color keeps the badge apart from the icon.
        rounded(cr, x0 - lw, y0 - lw, bw + 2.0 * lw, bh + 2.0 * lw, bh / 2.0 + lw);
        rgb(cr, t.fill);
        cr.fill()?;
        rounded(cr, x0, y0, bw, bh, bh / 2.0);
        rgb(cr, t.selection);
        cr.fill()?;
        let ink = if contrast(0xffffff, t.selection) >= 3.0 { 0xffffff } else { 0x111827 };
        cr.set_matrix(Matrix::new(s, 0.0, 0.0, s, x0 + (bw - tw) / 2.0, y0 + (bh - th) / 2.0));
        cr.move_to(0.0, 0.0);
        rgb(cr, ink);
        pangocairo::functions::show_layout(cr, &l);
        cr.identity_matrix();
        Ok(())
    }

    /// The tip TEXT of the button BUTTON [X0 Y0 X1 Y1] of the bar BAR, in pixels: below a bar
    /// at the top, above a bar at the bottom, at the side of a bar at the left or the right.
    /// It stays in the canvas.
    #[allow(clippy::too_many_arguments)]
    fn draw_tip(&self, cr: &Context, width: f64, height: f64, text: &str, bar: [f64; 4], button: [f64; 4], tb: &Toolbar) -> Result<(), cairo::Error> {
        let (s, t) = (self.pixel_scale, &self.theme);
        let l = new_layout(&self.pango, &self.font, TIP_W);
        l.set_ellipsize(pango::EllipsizeMode::End);
        l.set_single_paragraph_mode(true);
        l.set_text(text);
        let (tw, th) = (units(l.size().0), units(l.size().1));
        let (w, h) = (((tw + 2.0 * TIP_PAD_X) * s).round(), ((th + 2.0 * TIP_PAD_Y) * s).round());
        let (gap, m) = (TIP_GAP * s, TB_MARGIN * s);
        let (cx, cy) = ((button[0] + button[2]) / 2.0, (button[1] + button[3]) / 2.0);
        let (x, y) = match (tb.vertical, tb.anchor) {
            (true, (ax, _)) if ax < 0.5 => (bar[2] + gap, cy - h / 2.0),
            (true, _) => (bar[0] - gap - w, cy - h / 2.0),
            (false, (_, ay)) if ay < 1.0 => (cx - w / 2.0, bar[3] + gap),
            (false, _) => (cx - w / 2.0, bar[1] - gap - h),
        };
        let x = x.min(width - m - w).max(m).round();
        let y = y.min(height - m - h).max(m).round();
        panel(cr, t, [x, y, w, h], TIP_RADIUS * s, s, s.round().max(1.0))?;
        cr.set_matrix(Matrix::new(s, 0.0, 0.0, s, x + TIP_PAD_X * s, y + (h - th * s) / 2.0));
        cr.move_to(0.0, 0.0);
        rgb(cr, t.title);
        pangocairo::functions::show_layout(cr, &l);
        cr.identity_matrix();
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn button(key: &str, state: ButtonState) -> ToolButton {
        ToolButton { key: key.into(), icon: None, tip: format!("Tip {key}"), state, badge: String::new(), progress: None }
    }

    fn render(s: &mut Scene, w: i32, h: i32) -> Vec<u32> {
        let mut px = vec![0u32; (w * h) as usize];
        unsafe { s.render(px.as_mut_ptr(), w, h, View { x: 0.0, y: 0.0, zoom: 1.0 }) }.unwrap();
        px
    }

    fn bar(place: &str, buttons: Vec<ToolButton>) -> Toolbar {
        let (anchor, vertical) = Toolbar::place(place).unwrap();
        Toolbar { anchor, vertical, buttons }
    }

    /// Three buttons, a separator and a button "off": 4 * 36 + 9 + 4 * 2 + 2 * 4 = 169 wide.
    fn five() -> Vec<ToolButton> {
        let mut v = vec![button("a", ButtonState::Normal), button("b", ButtonState::On), button("", ButtonState::Normal)];
        v.push(button("c", ButtonState::Normal));
        v.push(button("d", ButtonState::Off));
        v
    }

    #[test]
    fn places_and_hits() {
        let (w, h) = (600, 400);
        for (place, x0, y0, bw, bh) in [
            ("top-left", 8.0, 8.0, 169.0, 44.0),
            ("top-right", 600.0 - 8.0 - 169.0, 8.0, 169.0, 44.0),
            ("bottom-left", 8.0, 400.0 - 8.0 - 44.0, 169.0, 44.0),
            ("bottom-right", 600.0 - 8.0 - 169.0, 400.0 - 8.0 - 44.0, 169.0, 44.0),
            ("top", ((600.0f64 - 169.0) / 2.0).round(), 8.0, 169.0, 44.0),
            ("bottom", ((600.0f64 - 169.0) / 2.0).round(), 400.0 - 8.0 - 44.0, 169.0, 44.0),
            ("left", 8.0, ((400.0f64 - 169.0) / 2.0).round(), 44.0, 169.0),
            ("right", 600.0 - 8.0 - 44.0, ((400.0f64 - 169.0) / 2.0).round(), 44.0, 169.0),
        ] {
            let mut s = Scene::default();
            s.put_node(Node { id: "n".into(), x: 0.0, y: 0.0, w: 600.0, h: 400.0, title: String::new(), markup: String::new(), kind: NodeKind::Card, color: None });
            s.toolbar = Some(bar(place, five()));
            render(&mut s, w, h);
            assert_eq!(s.toolbar_map.as_ref().unwrap().bar, [x0, y0, x0 + bw, y0 + bh], "{place}");
            // The first button: 4 pixels in the bar, 36 wide.
            let (fx, fy) = (x0 + 4.0 + 18.0, y0 + 4.0 + 18.0);
            assert_eq!(s.toolbar_hit(fx, fy), Some("a".into()), "{place}");
            // The second button along the bar.
            let (sx, sy) = if bw > bh { (fx + 38.0, fy) } else { (fx, fy + 38.0) };
            assert_eq!(s.toolbar_hit(sx, sy), Some("b".into()), "{place}");
            // The button "off" (the last one) and the separator are the bar.
            let (ox, oy) = if bw > bh { (x0 + bw - 4.0 - 18.0, fy) } else { (fx, y0 + bh - 4.0 - 18.0) };
            assert_eq!(s.toolbar_hit(ox, oy), Some("".into()), "{place}");
            let (px, py) = if bw > bh { (x0 + 4.0 + 2.0 * 38.0 + 4.0, fy) } else { (fx, y0 + 4.0 + 2.0 * 38.0 + 4.0) };
            assert_eq!(s.toolbar_hit(px, py), Some("".into()), "{place}");
            // Out of the bar: the node, not the toolbar.
            assert_eq!(s.toolbar_hit(x0 - 2.0, y0 - 2.0), None, "{place}");
            assert_eq!(s.toolbar_hit(300.0, 200.0), None, "{place}");
        }
    }

    #[test]
    fn hit_follows_the_view_and_the_scale() {
        let mut s = Scene { pixel_scale: 2.0, toolbar: Some(bar("top-left", five())), ..Scene::default() };
        let mut px = vec![0u32; 800 * 600];
        unsafe { s.render(px.as_mut_ptr(), 800, 600, View { x: 100.0, y: 50.0, zoom: 2.0 }) }.unwrap();
        // The bar is at pixel 16, 16, 88 pixels high: world 108, 58, 44 units high.
        let [x0, y0, _, y1] = s.toolbar_map.as_ref().unwrap().bar;
        assert_eq!((x0, y0, y1 - y0), (108.0, 58.0, 44.0));
        assert_eq!(s.toolbar_hit(108.0 + 4.0 + 18.0, 58.0 + 22.0), Some("a".into()));
    }

    #[test]
    fn pill_ring_badge_and_tip_draw() {
        let mut s = Scene::default();
        let plain = render(&mut s, 600, 400);
        let mut b = five();
        b[0].progress = Some(0.6);
        b[3].badge = "3".into();
        s.toolbar = Some(bar("top-left", b));
        let px = render(&mut s, 600, 400);
        let t = s.theme.clone();
        let at = |x: usize, y: usize| px[y * 600 + x];
        let near = |p: u32, c: u32, tol: i32| (0..3).all(|k| (((p >> (8 * k)) & 0xff) as i32 - ((c >> (8 * k)) & 0xff) as i32).abs() <= tol);
        // The pill: the node fill in the bar, the background out of its round corner.
        assert_eq!(at(100, 45), 0xff000000 | t.fill);
        assert_eq!(at(9, 9), plain[9 * 600 + 9]);
        // A soft shadow below the bar.
        assert_ne!(at(100, 53), plain[53 * 600 + 100]);
        // The ring of the first button (center 30, 30, radius 15): the selection color at the
        // top (the start), the track at the left (past 0.6 of the turn).
        assert!(near(at(30, 15), t.selection, 40), "{:x}", at(30, 15));
        let track = mix(t.fill, t.text, 0.15);
        assert!(near(at(15, 30), track, 12), "{:x}", at(15, 30));
        // The badge of button "c" (x 99 to 135): a pill from x 121 to 137, y 10 to 26.
        assert!(near(at(123, 18), t.selection, 30), "{:x}", at(123, 18));
        // The button "on" has a light fill of the selection color.
        assert!(near(at(52, 30), mix(t.fill, t.selection, 0.16), 2), "{:x}", at(52, 30));
        // No tip without a hover. With a hover on "c", a tip below the bar.
        let row = |px: &[u32], y: usize| (100..200).any(|x| px[y * 600 + x] != plain[y * 600 + x]);
        assert!(!row(&px, 70));
        s.toolbar_hover = Some("c".into());
        let hovered = render(&mut s, 600, 400);
        assert!(row(&hovered, 70));
        // The hovered button has a darker fill than the bar.
        assert!(near(hovered[30 * 600 + 103], mix(t.fill, t.title, 0.10), 2), "{:x}", hovered[30 * 600 + 103]);
        // A hover on the button "off" gives no tip.
        s.toolbar_hover = Some("d".into());
        assert!(!row(&render(&mut s, 600, 400), 70));
        // No toolbar: no draw and no hit.
        s.toolbar = None;
        assert_eq!(render(&mut s, 600, 400), plain);
        assert_eq!(s.toolbar_hit(30.0, 30.0), None);
    }
}
