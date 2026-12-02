//! Card styles (`Scene::set_node_style`): a silhouette, an outline, a halo, a mark, a
//! surface, a presence and a stack on a `card` node, as the tag styles of Toko. A child
//! module of `render`: it uses its private fields and helpers. Sizes are world units at a
//! zoom of 1, lines are logical pixels (as the card border).

use std::cell::RefCell;
use std::f64::consts::{FRAC_PI_2, PI, SQRT_2};

use super::*;

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Silhouette {
    Note,
    BubbleLeft,
    BubbleRight,
    Letter,
    Ticket,
    Tab,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Outline {
    Rail,
    Dashed,
    Double,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Mark {
    Stamp,
    Sticker,
    Badge,
    Watermark,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Surface {
    Tint,
    Lined,
    Grid,
    Hatched,
    Striped,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Presence {
    Faded,
    Struck,
    Raised,
    Flat,
}

/// The icon of a mark. Two icons are equal when they come from the same load.
#[derive(Clone)]
pub struct Icon(pub Rc<Image>);

impl std::fmt::Debug for Icon {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Icon({})", self.0.id())
    }
}

impl PartialEq for Icon {
    fn eq(&self, o: &Icon) -> bool {
        self.0.id() == o.0.id()
    }
}

/// The style of a card. The default draws the card as without a style.
#[derive(Clone, PartialEq, Default)]
pub struct Style {
    pub silhouette: Option<Silhouette>,
    pub outline: Option<Outline>,
    pub halo: bool,
    pub mark: Option<Mark>,
    pub icon: Option<Icon>,
    /// The text of a badge (in place of the icon) and of a tab. Empty: none.
    pub label: String,
    pub surface: Option<Surface>,
    pub presence: Option<Presence>,
    /// 2 or more: two sheets behind the card. 0: none.
    pub stack: u32,
    /// None: the node color in a tone for lines, else the selection color.
    pub color: Option<u32>,
}

/// The value of the name S in NAMES, None for no name, or an error for an unknown name.
pub fn pick<T: Copy>(s: Option<&str>, names: &[(&str, T)], what: &str) -> Result<Option<T>, String> {
    match s {
        None => Ok(None),
        Some(s) => names.iter().find(|(n, _)| *n == s).map(|(_, v)| Some(*v)).ok_or(format!("Unknown {what}: {s}")),
    }
}

pub const SILHOUETTES: [(&str, Silhouette); 6] = [
    ("note", Silhouette::Note),
    ("bubble-left", Silhouette::BubbleLeft),
    ("bubble-right", Silhouette::BubbleRight),
    ("letter", Silhouette::Letter),
    ("ticket", Silhouette::Ticket),
    ("tab", Silhouette::Tab),
];
pub const OUTLINES: [(&str, Outline); 3] = [("rail", Outline::Rail), ("dashed", Outline::Dashed), ("double", Outline::Double)];
pub const MARKS: [(&str, Mark); 4] = [("stamp", Mark::Stamp), ("sticker", Mark::Sticker), ("badge", Mark::Badge), ("watermark", Mark::Watermark)];
pub const SURFACES: [(&str, Surface); 5] =
    [("tint", Surface::Tint), ("lined", Surface::Lined), ("grid", Surface::Grid), ("hatched", Surface::Hatched), ("striped", Surface::Striped)];
pub const PRESENCES: [(&str, Presence); 4] =
    [("faded", Presence::Faded), ("struck", Presence::Struck), ("raised", Presence::Raised), ("flat", Presence::Flat)];

/// Under this user zoom (pixels per world unit over the pixel scale), the card is far: no
/// halo, no surface texture and no watermark.
pub const NEAR: f64 = 0.4;
/// Opacity factor of a faded card.
pub const FADED: f64 = 0.55;
/// The smallest size of a mark on the screen, in logical pixels: a sticker, a stamp and the
/// height of a badge. Under it, the mark keeps this size (it grows on the card).
const STICKER_MIN_PX: f64 = 22.0;
const STAMP_MIN_PX: f64 = 24.0;
const BADGE_MIN_PX: f64 = 16.0;
const NOTE_R: f64 = 2.0;
const NOTE_FOLD: f64 = 18.0;
const BUBBLE_R: f64 = 14.0;
const BUBBLE_TIP_R: f64 = 4.0;
/// The tail of a bubble: its side is TAIL_X from the corner, it is TAIL_W wide and TAIL_H high
/// (a 3-4-5 triangle: the inset math of `path` uses it).
const TAIL_X: f64 = 6.0;
const TAIL_W: f64 = 16.0;
const TAIL_H: f64 = 12.0;
const LETTER_R: f64 = 4.0;
/// Depth of the flap of a letter: above the title.
const FLAP: f64 = 8.0;
const TICKET_R: f64 = 6.0;
const NOTCH: f64 = 9.0;
const TAB_H: f64 = 18.0;
const TAB_R: f64 = 6.0;
const TAB_PAD: f64 = 8.0;
/// Width of a tab without a label.
const TAB_W: f64 = 40.0;
/// Height of the colored band at the top of a tab, in logical pixels.
const TAB_BAND_PX: f64 = 2.0;
const RAIL_PX: f64 = 3.0;
/// Dash and gap of a dashed outline, in logical pixels.
const DASH_PX: [f64; 2] = [4.0, 3.0];
const STICKER: f64 = 24.0;
const STAMP: f64 = 44.0;
const BADGE_H: f64 = 18.0;
/// Size of the label text of a badge and a tab, a part of the theme font.
const SMALL_TEXT: f64 = 0.8;
/// Offsets of the two sheets of a stack.
const SHEETS: [f64; 2] = [8.0, 4.0];
/// The halo, as the CSS of the mockup: a ring of 1 logical pixel with the opacity GLOW_RING,
/// and a glow that fades from GLOW_A with a Gaussian of width GLOW_SIGMA logical pixels, out
/// to GLOW_REACH_PX.
const GLOW_RING: f64 = 0.35;
const GLOW_A: f64 = 0.24;
const GLOW_SIGMA: f64 = 10.0;
const GLOW_REACH_PX: f64 = 22.0;

/// The look of a card with a style, for one frame.
pub(super) struct Card {
    /// The box [X0 Y0 X1 Y1] on pixel edges.
    pub b: [f64; 4],
    /// Corner radii (top left, top right, bottom right, bottom left) in whole pixels.
    pub r: [f64; 4],
    pub sil: Option<Silhouette>,
    /// Tab width, 0 without a tab.
    pub tab: f64,
}

impl Style {
    /// True when the card has its normal shadow.
    pub fn shadow(&self) -> bool {
        !matches!(self.presence, Some(Presence::Flat)) && !(self.silhouette == Some(Silhouette::Note) && self.presence != Some(Presence::Raised))
    }

    /// True for a halo at the user zoom NEAR.
    fn glow(&self, near: bool) -> bool {
        self.halo && near && self.presence != Some(Presence::Faded)
    }

    /// The fill of a card of fill FILL with the style color C: a tint or the striped gray.
    pub fn fill(&self, fill: u32, c: u32, t: &Theme) -> u32 {
        match self.surface {
            Some(Surface::Tint) => mix(fill, c, if tone::dark(t.background) { 0.1 } else { 0.08 }),
            Some(Surface::Striped) => mix(fill, t.title, 0.025),
            _ => fill,
        }
    }

    /// The style color: the color of the style, else a tone of the node color NODE for lines,
    /// else the selection color.
    pub fn color(&self, node: Option<u32>, t: &Theme) -> u32 {
        self.color.or(node.map(|c| tone::edge(c, t.background))).unwrap_or(t.selection)
    }

    /// World units that the look reaches out of the node box at ZOOM with the pixel scale S.
    pub fn reach(&self, zoom: f64, s: f64) -> f64 {
        let px = s / zoom;
        let mut r: f64 = 0.0;
        if self.glow(zoom / s >= NEAR) {
            r = GLOW_REACH_PX * px;
        }
        if self.stack >= 2 {
            r = r.max(SHEETS[0] + 1.0);
        }
        r = match self.silhouette {
            Some(Silhouette::Tab) => r.max(TAB_H + 1.0),
            Some(Silhouette::BubbleLeft | Silhouette::BubbleRight) => r.max(TAIL_H + 1.0),
            _ => r,
        };
        match self.mark {
            Some(Mark::Sticker) => r.max(STICKER * 0.375 * mark_scale(zoom, s, STICKER, STICKER_MIN_PX) + 2.0 * px),
            Some(Mark::Badge) => r.max(BADGE_H / 2.0 * mark_scale(zoom, s, BADGE_H, BADGE_MIN_PX) + 2.0 * px),
            _ => r,
        }
    }
}

/// World units for one unit of a mark of SIZE that keeps at least MIN logical pixels on the
/// screen, at ZOOM with the pixel scale S: 1 when the mark is large enough.
fn mark_scale(zoom: f64, s: f64, size: f64, min: f64) -> f64 {
    zoom.max(min / size * s) / zoom
}

thread_local! {
    /// Tiles of the line textures by (hatched, side, line width x 100, color, opacity x 1000).
    static TILES: RefCell<HashMap<(bool, i32, i32, u32, i32), SurfacePattern>> = RefCell::new(HashMap::new());
}

/// A repeating tile of N x N pixels with a line at 45 degrees of width LW pixels (along x)
/// in the color INK: "/" when HATCHED, else "\". One period of the lines is N pixels along x.
fn lines_tile(hatched: bool, n: i32, lw: f64, (c, a): (u32, f64)) -> Result<SurfacePattern, cairo::Error> {
    let key = (hatched, n, (lw * 100.0).round() as i32, c, (a * 1000.0).round() as i32);
    if let Some(p) = TILES.with(|t| t.borrow().get(&key).cloned()) {
        return Ok(p);
    }
    let s = ImageSurface::create(Format::ARgb32, n, n)?;
    let cr = Context::new(&s)?;
    let f = n as f64;
    // The line and its copies one period to each side, so that the tile wraps.
    for k in [-f, 0.0, f] {
        if hatched {
            cr.move_to(k, f);
            cr.line_to(k + f, 0.0);
            cr.line_to(k + f + lw, 0.0);
            cr.line_to(k + lw, f);
        } else {
            cr.move_to(k, 0.0);
            cr.line_to(k + f, f);
            cr.line_to(k + f + lw, f);
            cr.line_to(k + lw, 0.0);
        }
        cr.close_path();
    }
    rgba(&cr, c, a);
    cr.fill()?;
    drop(cr);
    let p = SurfacePattern::create(&s);
    p.set_extend(cairo::Extend::Repeat);
    TILES.with(|t| {
        let mut t = t.borrow_mut();
        // ponytail: a small cache that drops all tiles when it is full; a zoom makes one tile for each pixel of period.
        if t.len() >= 64 {
            t.clear();
        }
        t.insert(key, p.clone());
    });
    Ok(p)
}

/// Adds a rounded rectangle with the radii R (top left, top right, bottom right, bottom left).
fn round_box(cr: &Context, [x0, y0, x1, y1]: [f64; 4], [tl, tr, br, bl]: [f64; 4]) {
    cr.new_sub_path();
    cr.arc(x1 - tr, y0 + tr, tr, -FRAC_PI_2, 0.0);
    cr.arc(x1 - br, y1 - br, br, 0.0, FRAC_PI_2);
    cr.arc(x0 + bl, y1 - bl, bl, FRAC_PI_2, PI);
    cr.arc(x0 + tl, y0 + tl, tl, PI, 1.5 * PI);
    cr.close_path();
}

impl Card {
    /// Adds the outline of the card, D inside its box (the tab is not a part of it).
    fn path(&self, cr: &Context, d: f64) {
        let [bx0, by0, bx1, by1] = self.b;
        let (x0, y0, x1, y1) = (bx0 + d, by0 + d, bx1 - d, by1 - d);
        let [tl, tr, br, bl] = self.r.map(|r| (r - d).max(0.0));
        let ym = (by0 + by1) / 2.0;
        // The notches of a ticket: circles on the sides, larger by D.
        let (nr, ny) = (NOTCH + d, ((NOTCH + d).powi(2) - d * d).sqrt());
        let ticket = self.sil == Some(Silhouette::Ticket) && by1 - by0 > 2.0 * (NOTCH + self.r[1]);
        cr.new_sub_path();
        cr.arc(x0 + tl, y0 + tl, tl, PI, 1.5 * PI);
        cr.arc(x1 - tr, y0 + tr, tr, -FRAC_PI_2, 0.0);
        if ticket {
            cr.line_to(x1, ym - ny);
            cr.arc_negative(bx1, ym, nr, (-ny).atan2(-d), ny.atan2(-d));
        }
        match self.sil {
            Some(Silhouette::Note) => {
                // The cut corner: the line x + y = X1 + Y1 - FOLD, moved in by D.
                let k = NOTE_FOLD - d * (2.0 - SQRT_2);
                cr.line_to(x1, y1 - k);
                cr.line_to(x1 - k, y1);
            }
            _ => cr.arc(x1 - br, y1 - br, br, 0.0, FRAC_PI_2),
        }
        // The tail of a bubble, moved in by D (see TAIL_W).
        match self.sil {
            Some(Silhouette::BubbleRight) => {
                cr.line_to(bx1 - TAIL_X - d, y1);
                cr.line_to(bx1 - TAIL_X - d, by1 + TAIL_H - 2.0 * d);
                cr.line_to(bx1 - TAIL_X - TAIL_W + d / 3.0, y1);
            }
            Some(Silhouette::BubbleLeft) => {
                cr.line_to(bx0 + TAIL_X + TAIL_W - d / 3.0, y1);
                cr.line_to(bx0 + TAIL_X + d, by1 + TAIL_H - 2.0 * d);
                cr.line_to(bx0 + TAIL_X + d, y1);
            }
            _ => {}
        }
        cr.arc(x0 + bl, y1 - bl, bl, FRAC_PI_2, PI);
        if ticket {
            cr.line_to(x0, ym + ny);
            cr.arc_negative(bx0, ym, nr, ny.atan2(d), (-ny).atan2(d));
        }
        cr.close_path();
    }

    /// Adds the tab above the top left corner, D inside its box (its bottom side stays).
    fn tab_path(&self, cr: &Context, d: f64) {
        let [x0, y0, ..] = self.b;
        let r = (TAB_R - d).max(0.0);
        round_box(cr, [x0 + d, y0 - TAB_H + d, x0 + self.tab - d, y0], [r, r, 0.0, 0.0]);
    }
}

impl Scene {
    /// Sets the style of node ID, None for no style. Returns false when the ID is unknown.
    pub fn set_node_style(&mut self, id: &str, style: Option<Style>) -> bool {
        let Some(&i) = self.index.get(id) else { return false };
        self.slots[i].style = style.map(Rc::new);
        true
    }

    /// The halo of a card of corner radius R in pixels in the color C (see `halo`).
    fn style_halo(&mut self, r: f64, c: u32) -> Result<&mut Halo, cairo::Error> {
        let s = self.pixel_scale;
        let key = (r, s, c, 1.0, 3);
        if let Some(i) = self.halos.iter().position(|h| h.key == key) {
            return Ok(&mut self.halos[i]);
        }
        // One layer for each pixel: the layer at the distance D adds the opacity that the
        // profile P gains from D + 1 to D (the layers paint over each other).
        let p = |d: f64| if d > GLOW_REACH_PX * s { 0.0 } else { GLOW_A * (-(d / (GLOW_SIGMA * s)).powi(2)).exp() };
        let mut layers: Vec<_> = (1..=(GLOW_REACH_PX * s).round() as i32)
            .rev()
            .map(|d| (0.0, d as f64, 1.0 - (1.0 - p(d as f64)) / (1.0 - p(d as f64 + 1.0))))
            .collect();
        layers.push((0.0, s.round().max(1.0), GLOW_RING));
        if self.halos.len() >= 16 {
            self.halos.clear();
        }
        self.halos.push(Halo::new(key, &layers)?);
        Ok(self.halos.last_mut().unwrap())
    }

    /// The label layout of TEXT (the theme font, drawn at SMALL_TEXT of its size), and its
    /// logical x, width and height in layout units.
    fn style_label(&mut self, text: &str) -> (pango::Layout, f64, f64, f64) {
        let l = self.labels.entry(text.to_string()).or_insert_with(|| dirty::new_label(&self.pango, &self.font, text)).clone();
        let r = l.extents().1;
        (l, units(r.x()), units(r.width()), units(r.height()))
    }

    /// The shape of the card of STYLE on the box B (on pixel edges) at ZOOM, with the
    /// corner radius R of a card without a style.
    pub(super) fn style_shape(&mut self, st: &Style, b: [f64; 4], r: f64, zoom: f64) -> Card {
        let dev = 1.0 / zoom;
        let side = (b[2] - b[0]).min(b[3] - b[1]);
        let whole = |v: f64| {
            let v = (v * zoom).min(side * zoom / 2.0).floor() * dev;
            if v < 2.0 * dev { 0.0 } else { v }
        };
        let r = match (st.silhouette, r) {
            (_, 0.0) => [0.0; 4],
            (Some(Silhouette::Note), _) => [whole(NOTE_R); 4],
            (Some(Silhouette::BubbleLeft), _) => [whole(BUBBLE_R), whole(BUBBLE_R), whole(BUBBLE_R), whole(BUBBLE_TIP_R)],
            (Some(Silhouette::BubbleRight), _) => [whole(BUBBLE_R), whole(BUBBLE_R), whole(BUBBLE_TIP_R), whole(BUBBLE_R)],
            (Some(Silhouette::Letter), _) => [whole(LETTER_R); 4],
            (Some(Silhouette::Ticket), _) => [whole(TICKET_R); 4],
            (Some(Silhouette::Tab), _) => [0.0, r, r, r],
            (None, _) => [r; 4],
        };
        let tab = match st.silhouette {
            Some(Silhouette::Tab) if st.label.is_empty() => TAB_W,
            Some(Silhouette::Tab) => {
                let (_, _, w, _) = self.style_label(&st.label);
                w * SMALL_TEXT + 2.0 * TAB_PAD
            }
            _ => 0.0,
        };
        Card { b, r, sil: st.silhouette, tab: ((tab * zoom).round() * dev).min(b[2] - b[0]) }
    }

    /// Draws what is under the card: the sheets of a stack (with their shadows when SHADOW)
    /// and the halo. CR has the world matrix WORLD. FADE is the focus fade of the colors.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn style_under(&mut self, cr: &Context, st: &Style, k: &Card, view: View, shadow: bool, (fill, border, c): (u32, u32, u32), fade: f64, frame: u64) -> Result<(), cairo::Error> {
        let (z, s) = (view.zoom, self.pixel_scale);
        let world = cr.matrix();
        let to_px = |v: f64, o: f64| ((v - o) * z).round();
        let rpx = (k.r[1] * z).round();
        if st.stack >= 2 {
            for off in SHEETS {
                let o = (off * z).round() / z;
                let b = [k.b[0] + o, k.b[1] + o, k.b[2] + o, k.b[3] + o];
                if shadow {
                    cr.identity_matrix();
                    let p = [to_px(b[0], view.x), to_px(b[1], view.y), to_px(b[2], view.x), to_px(b[3], view.y)];
                    self.halo(rpx, 0)?.draw(cr, p, frame, 1.0 - fade)?;
                    cr.set_matrix(world);
                }
                let bw = (s.round().max(1.0)) / z;
                card(cr, b, k.r[1], bw, fill, border)?;
            }
        }
        if st.glow(z / s >= NEAR) {
            let p = [to_px(k.b[0], view.x), to_px(k.b[1], view.y), to_px(k.b[2], view.x), to_px(k.b[3], view.y)];
            cr.identity_matrix();
            self.style_halo(rpx, c)?.draw(cr, p, frame, 1.0 - fade)?;
            cr.set_matrix(world);
        }
        Ok(())
    }

    /// Draws the card K of STYLE: its fill, border, outline, silhouette details, surface and
    /// watermark, under the text. BW is the border width, C the style color, INK its tone for
    /// marks and text, TITLE the title color.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn style_card(&mut self, cr: &Context, st: &Style, k: &Card, view: View, bw: f64, (fill, border, title, c, ink): (u32, u32, u32, u32, u32), text: Option<(f64, f64)>) -> Result<(), cairo::Error> {
        let (z, s) = (view.zoom, self.pixel_scale);
        let px = s / z;
        let whole = |n: f64| (n * s).round().max(1.0) / z;
        let near = z / s >= NEAR;
        let dark = tone::dark(self.theme.background);
        let [x0, y0, x1, y1] = k.b;
        // The tab: below the card, so that the top border of the card stays.
        if k.tab > 0.0 {
            k.tab_path(cr, 0.0);
            rgb(cr, border);
            cr.fill()?;
            k.tab_path(cr, bw);
            rgb(cr, fill);
            cr.fill()?;
            cr.save()?;
            k.tab_path(cr, bw);
            cr.clip();
            cr.rectangle(x0, y0 - TAB_H, k.tab, bw + whole(TAB_BAND_PX));
            rgb(cr, c);
            cr.fill()?;
            cr.restore()?;
        }
        match st.outline {
            Some(Outline::Dashed) => {
                k.path(cr, 0.0);
                rgb(cr, fill);
                cr.fill()?;
                k.path(cr, bw / 2.0);
                rgb(cr, mix(border, c, 0.65));
                cr.set_line_width(bw);
                cr.set_dash(&DASH_PX.map(|v| v * px), 0.0);
                cr.stroke()?;
                cr.set_dash(&[], 0.0);
            }
            Some(Outline::Double) => {
                let line = mix(border, c, 0.6);
                for (n, col) in [line, fill, line, fill].into_iter().enumerate() {
                    k.path(cr, n as f64 * bw);
                    rgb(cr, col);
                    cr.fill()?;
                }
            }
            // A card with its normal shape: the fast draw of a card without a style.
            _ if k.sil.is_none() && k.r.iter().all(|&r| r == k.r[0]) && (k.r[0] == 0.0 || k.r[0] >= bw) => card(cr, k.b, k.r[0], bw, fill, border)?,
            _ => {
                k.path(cr, 0.0);
                rgb(cr, border);
                cr.fill()?;
                k.path(cr, bw);
                rgb(cr, fill);
                cr.fill()?;
            }
        }
        if st.outline == Some(Outline::Rail) {
            cr.save()?;
            k.path(cr, 0.0);
            cr.clip();
            cr.rectangle(x0, y0, whole(RAIL_PX), y1 - y0);
            rgb(cr, c);
            cr.fill()?;
            cr.restore()?;
        }
        // The inside of the card: the details, the surface and the watermark.
        let texture = near && matches!(st.surface, Some(Surface::Lined | Surface::Grid | Surface::Hatched | Surface::Striped));
        let watermark = near && st.mark == Some(Mark::Watermark) && st.icon.is_some();
        if !(texture || watermark || matches!(k.sil, Some(Silhouette::Note | Silhouette::Letter))) {
            return Ok(());
        }
        cr.save()?;
        k.path(cr, bw);
        cr.clip();
        match k.sil {
            Some(Silhouette::Note) => {
                // The fold: the half of the corner square on the side of the card.
                let f = NOTE_FOLD;
                cr.move_to(x1 - f, y1 - f);
                cr.line_to(x1, y1 - f);
                cr.line_to(x1 - f, y1);
                cr.close_path();
                rgb(cr, mix(fill, c, 0.22));
                cr.fill()?;
                cr.move_to(x1, y1 - f);
                cr.line_to(x1 - f, y1 - f);
                cr.line_to(x1 - f, y1);
                rgba(cr, 0x000000, 0.06);
                cr.set_line_width(px);
                cr.stroke()?;
            }
            Some(Silhouette::Letter) => {
                let xm = (x0 + x1) / 2.0;
                cr.move_to(x0, y0);
                cr.line_to(xm, y0 + FLAP);
                cr.line_to(x1, y0);
                rgba(cr, c, 0.07);
                cr.fill_preserve()?;
                rgb(cr, mix(border, c, 0.55));
                cr.set_line_width(px);
                cr.stroke()?;
            }
            _ => {}
        }
        let soft = |light: f64, dark_a: f64| if dark { dark_a } else { light };
        match st.surface {
            Some(Surface::Lined) if near => {
                // A line under each body line (PITCH from the body layout), from the line under the title.
                let (top, pitch) = text.unwrap_or((PAD + 17.0, 17.0));
                let lw = whole(1.0);
                let mut y = top - 1.5;
                while y0 + y < y1 {
                    let ly = ((y0 + y - view.y) * z).round() / z + view.y;
                    cr.rectangle(x0, ly, x1 - x0, lw);
                    y += pitch;
                }
                rgba(cr, c, 0.3);
                cr.fill()?;
            }
            Some(Surface::Grid) if near => {
                let (lw, step) = (whole(1.0), 12.0);
                let snap = |v: f64, o: f64| ((v - o) * z).round() / z + o;
                let mut x = x0 + step;
                while x < x1 {
                    cr.rectangle(snap(x, view.x), y0, lw, y1 - y0);
                    x += step;
                }
                let mut y = y0 + step;
                while y < y1 {
                    cr.rectangle(x0, snap(y, view.y), x1 - x0, lw);
                    y += step;
                }
                // One fill: a crossing has the color of one line.
                rgba(cr, c, soft(0.13, 0.09));
                cr.fill()?;
            }
            Some(Surface::Hatched | Surface::Striped) if near => {
                // Lines at 45 degrees: "/" for hatched (1.5 wide every 8), "\" for striped (1
                // every 6), from a tile of whole pixels that repeats from the card corner.
                let hatched = st.surface == Some(Surface::Hatched);
                let (lw, step) = if hatched { (1.5, 8.0) } else { (1.0, 6.0) };
                let ink = if hatched { (c, soft(0.24, 0.13)) } else { (title, 0.07) };
                let p = lines_tile(hatched, (step * SQRT_2 * z).round().max(3.0) as i32, lw * SQRT_2 * z, ink)?;
                let (ax, ay) = (((x0 - view.x) * z).round(), ((y0 - view.y) * z).round());
                p.set_matrix(Matrix::new(z, 0.0, 0.0, z, -view.x * z - ax, -view.y * z - ay));
                cr.set_source(&p)?;
                cr.paint()?;
            }
            _ => {}
        }
        if let (Some(Mark::Watermark), Some(icon), true) = (st.mark, &st.icon, near) {
            let side = ((y1 - y0) * 0.75).min((x1 - x0) * 0.5);
            let n = (side * z).round();
            if n >= 4.0 {
                let side = n / z;
                let (wx, wy) = (((x1 - side - 8.0 - view.x) * z).round() / z + view.x, ((y1 - side - 6.0 - view.y) * z).round() / z + view.y);
                image::draw_mask(cr, &icon.0, [wx, wy, side, side], n as i32, Some((ink, soft(0.09, 0.12))), 0.0)?;
            }
        }
        cr.restore()
    }

    /// Draws what is above the text: the line through the title and the tab label. TITLE_BOX is the box [X Y W H] of the title when the text shows as text.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn style_over(&mut self, cr: &Context, st: &Style, k: &Card, view: View, (fill, title, ink): (u32, u32, u32), title_box: Option<[f64; 4]>, draw_text: bool) -> Result<(), cairo::Error> {
        let (z, s) = (view.zoom, self.pixel_scale);
        let world = cr.matrix();
        let whole = |n: f64| (n * s).round().max(1.0) / z;
        let snap = |v: f64, o: f64| ((v - o) * z).round() / z + o;
        let [x0, y0, ..] = k.b;
        let zt = text_zoom(z, s);
        if let (Some(Presence::Struck), Some([tx, ty, tw, th])) = (st.presence, title_box) {
            let lw = whole(1.5);
            cr.rectangle(tx, snap(ty + th * 0.55, view.y) - lw / 2.0, tw, lw);
            rgb(cr, mix(title, fill, 0.45));
            cr.fill()?;
        }
        if k.tab > 0.0 && !st.label.is_empty() && draw_text {
            let (l, lx, lw, lh) = self.style_label(&st.label);
            let kz = zt * SMALL_TEXT;
            let (ox, oy) = (x0 + (k.tab - lw * SMALL_TEXT) / 2.0, y0 - TAB_H + (TAB_H + whole(TAB_BAND_PX) - lh * SMALL_TEXT) / 2.0);
            rgb(cr, ink);
            text_origin(cr, kz, (ox - view.x) * z - lx * kz, (oy - view.y) * z);
            pangocairo::functions::show_layout(cr, &l);
            cr.set_matrix(world);
        }
        Ok(())
    }

    /// Draws the mark of STYLE on the card K, above the text. The colors are FILL, BORDER,
    /// TITLE, the style color C and its INK.
    pub(super) fn style_mark(&mut self, cr: &Context, st: &Style, k: &Card, view: View, (fill, border, title, c, ink): (u32, u32, u32, u32, u32), draw_text: bool) -> Result<(), cairo::Error> {
        let (z, s) = (view.zoom, self.pixel_scale);
        let world = cr.matrix();
        let whole = |n: f64| (n * s).round().max(1.0) / z;
        let snap = |v: f64, o: f64| ((v - o) * z).round() / z + o;
        let dark = tone::dark(self.theme.background);
        let [x0, y0, x1, _] = k.b;
        let zt = text_zoom(z, s);
        let Some(mark) = st.mark else { return Ok(()) };
        // A text draw leaves a current point: the first arc must not join it.
        cr.new_path();
        // A mark keeps at least a size on the screen: KM world units per mark unit.
        let km = match mark {
            Mark::Sticker => mark_scale(z, s, STICKER, STICKER_MIN_PX),
            Mark::Stamp => mark_scale(z, s, STAMP, STAMP_MIN_PX),
            _ => mark_scale(z, s, BADGE_H, BADGE_MIN_PX),
        };
        let icon = st.icon.as_ref().map(|i| i.0.clone());
        // The icon in the box of side SIDE at CX CY (world), in COLOR, rotated by ANGLE.
        let draw_icon = |cx: f64, cy: f64, side: f64, col: (u32, f64), bold: f64, angle: f64| -> Result<(), cairo::Error> {
            let Some(img) = &icon else { return Ok(()) };
            let n = (side * z).round();
            if n < 3.0 {
                return Ok(());
            }
            let side = n / z;
            let (cx, cy) = if angle == 0.0 { (snap(cx - side / 2.0, view.x) + side / 2.0, snap(cy - side / 2.0, view.y) + side / 2.0) } else { (cx, cy) };
            cr.save()?;
            cr.translate(cx, cy);
            cr.rotate(angle);
            image::draw_mask(cr, img, [-side / 2.0, -side / 2.0, side, side], n as i32, Some(col), bold)?;
            cr.restore()
        };
        match mark {
            Mark::Watermark => {}
            Mark::Sticker => {
                // A filled disc over the top right corner, a ring in the board color, a white icon.
                let d = STICKER * km;
                let (cx, cy) = (x1 - d / 8.0, y0 + d / 8.0);
                cr.arc(cx, cy + km, d / 2.0, 0.0, 2.0 * PI);
                rgba(cr, 0x000000, 0.12);
                cr.fill()?;
                cr.arc(cx, cy, d / 2.0, 0.0, 2.0 * PI);
                rgb(cr, self.theme.background);
                cr.fill()?;
                cr.arc(cx, cy, d / 2.0 - 2.0 * km, 0.0, 2.0 * PI);
                rgb(cr, mix(c, 0x000000, 0.12));
                cr.fill()?;
                draw_icon(cx, cy, d / 2.0, (0xffffff, 1.0), d / 2.0 * 0.04, 0.0)?;
            }
            Mark::Stamp => {
                // A round rubber stamp: two rings and the icon, tilted, ink with uneven opacity.
                let d = STAMP * km;
                // On a small card, at the middle of its height.
                let (cx, cy) = (x1 - d / 2.0 - 8.0 * km, (y0 + d / 2.0 + 6.0 * km).min((y0 + k.b[3]) / 2.0));
                let alpha = if dark { 0.66 } else { 0.6 };
                let ink = mix(c, title, 0.22);
                // The source is a gradient of the ink with an uneven opacity, along 105
                // degrees in CSS: to the right and a bit down.
                let (ux, uy) = (105f64.to_radians().sin() * d / 2.0, -105f64.to_radians().cos() * d / 2.0);
                let g = cairo::LinearGradient::new(cx - ux, cy - uy, cx + ux, cy + uy);
                let f = |s: u32| ((ink >> s) & 0xff) as f64 / 255.0;
                for (o, a) in [(0.0, 1.0), (0.35, 1.0), (0.52, 0.72), (0.7, 1.0), (1.0, 0.85)] {
                    g.add_color_stop_rgba(o, f(16), f(8), f(0), a * alpha);
                }
                cr.arc(cx, cy, d / 2.0 - 1.25 * km, 0.0, 2.0 * PI);
                cr.set_source(&g)?;
                cr.set_line_width(2.5 * km);
                cr.stroke()?;
                cr.arc(cx, cy, d / 2.0 - 4.5 * km, 0.0, 2.0 * PI);
                cr.set_line_width(km);
                cr.stroke()?;
                if let Some(img) = &icon {
                    let n = (d * 0.5 * z).round();
                    if n >= 3.0 {
                        let side = n / z;
                        cr.save()?;
                        cr.translate(cx, cy);
                        cr.rotate(-8f64.to_radians());
                        image::draw_mask(cr, img, [-side / 2.0, -side / 2.0, side, side], n as i32, Some((ink, 0.9 * alpha)), side * 0.05)?;
                        cr.restore()?;
                    }
                }
            }
            Mark::Badge => {
                // A pill on the top border at the left: the label or the icon.
                let h = BADGE_H * km;
                let label = if st.label.is_empty() { None } else { Some(self.style_label(&st.label)) };
                let kz = zt * SMALL_TEXT * km;
                let content = match &label {
                    Some((_, _, lw, _)) => lw * SMALL_TEXT * km,
                    None => h * 0.62,
                };
                let w = content + h * 0.8;
                let (bx, by) = (snap(x0 + 10.0 * km, view.x), snap(y0 - h / 2.0, view.y));
                let bw = whole(1.0);
                rounded(cr, bx + bw / 2.0, by + bw / 2.0, w - bw, h - bw, (h - bw) / 2.0);
                rgb(cr, mix(fill, c, 0.12));
                cr.fill_preserve()?;
                rgb(cr, mix(border, c, 0.5));
                cr.set_line_width(bw);
                cr.stroke()?;
                match label {
                    Some((l, lx, _, lh)) if draw_text || km > 1.0 => {
                        rgb(cr, ink);
                        let oy = by + (h - lh * SMALL_TEXT * km) / 2.0;
                        text_origin(cr, kz, (bx + h * 0.4 - view.x) * z - lx * kz, (oy - view.y) * z);
                        pangocairo::functions::show_layout(cr, &l);
                        cr.set_matrix(world);
                    }
                    Some(_) => {}
                    None => draw_icon(bx + w / 2.0, by + h / 2.0, content, (ink, 1.0), content * 0.03, 0.0)?,
                }
            }
        }
        Ok(())
    }
}
