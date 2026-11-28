//! Renderer: draws a scene into an ARGB32 pixel buffer with Cairo and Pango.
//! This module does not use the `emacs` crate.

use cairo::{Context, Format, ImageSurface};
use pango::prelude::*;

pub struct Node {
    pub x: f64,
    pub y: f64,
    pub w: f64,
    pub h: f64,
    pub title: String,
    pub body: String,
    /// Fill color as 0xRRGGBB.
    pub color: u32,
    pub selected: bool,
}

#[derive(Clone, Copy)]
pub struct View {
    pub x: f64,
    pub y: f64,
    pub zoom: f64,
}

pub struct Scene {
    /// Change the text or the size of a node only with `set_nodes`, so that its layouts stay correct.
    pub nodes: Vec<Node>,
    pub edges: Vec<(usize, usize)>,
    /// Number of nodes drawn (not culled) in the last frame.
    pub drawn: usize,
    pango: pango::Context,
    /// Title and body layouts per node, made lazily at zoom 1.
    layouts: Vec<Option<(pango::Layout, pango::Layout)>>,
}

const PAD: f64 = 10.0;
const RADIUS: f64 = 8.0;

fn rgb(cr: &Context, c: u32) {
    let f = |s: u32| ((c >> s) & 0xff) as f64 / 255.0;
    cr.set_source_rgb(f(16), f(8), f(0));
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
        Scene { nodes: Vec::new(), edges: Vec::new(), drawn: 0, pango, layouts: Vec::new() }
    }
}

impl Scene {
    /// Replaces all nodes. Keeps the layouts of a node whose text and size did not change.
    pub fn set_nodes(&mut self, nodes: Vec<Node>) {
        self.layouts.resize_with(nodes.len(), || None);
        for (i, (old, new)) in self.nodes.iter().zip(&nodes).enumerate() {
            if old.title != new.title || old.body != new.body || old.w != new.w || old.h != new.h {
                self.layouts[i] = None;
            }
        }
        self.nodes = nodes;
    }

    fn layouts(&mut self, i: usize) -> &(pango::Layout, pango::Layout) {
        let (n, ctx) = (&self.nodes[i], &self.pango);
        self.layouts[i].get_or_insert_with(|| {
            let inner_w = ((n.w - 2.0 * PAD).max(1.0) * pango::SCALE as f64) as i32;
            let title = pango::Layout::new(ctx);
            title.set_font_description(Some(&pango::FontDescription::from_string("Sans Bold 10")));
            title.set_width(inner_w);
            title.set_ellipsize(pango::EllipsizeMode::End);
            title.set_single_paragraph_mode(true);
            title.set_text(&n.title);
            let title_h = title.size().1;
            let body = pango::Layout::new(ctx);
            body.set_font_description(Some(&pango::FontDescription::from_string("Sans 9")));
            body.set_width(inner_w);
            body.set_wrap(pango::WrapMode::Word);
            let inner_h = ((n.h - 2.0 * PAD) * pango::SCALE as f64) as i32 - title_h;
            body.set_height(inner_h.max(1));
            body.set_ellipsize(pango::EllipsizeMode::End);
            body.set_text(&n.body);
            (title, body)
        })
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
        rgb(cr, 0xf6f7f9);
        cr.paint()?;
        cr.translate(-view.x * z, -view.y * z);
        cr.scale(z, z);
        // Visible world rectangle.
        let (vx0, vy0, vx1, vy1) = (view.x, view.y, view.x + width / z, view.y + height / z);
        let outside = |x0: f64, y0: f64, x1: f64, y1: f64| x1 < vx0 || x0 > vx1 || y1 < vy0 || y0 > vy1;

        // Edges: one path, one stroke.
        let n = self.nodes.len();
        for &(a, b) in &self.edges {
            if a >= n || b >= n {
                continue;
            }
            let (a, b) = (&self.nodes[a], &self.nodes[b]);
            let (x0, y0) = (a.x + a.w, a.y + a.h / 2.0);
            let (x3, y3) = (b.x, b.y + b.h / 2.0);
            if outside(x0.min(x3), y0.min(y3), x0.max(x3), y0.max(y3)) {
                continue;
            }
            let dx = ((x3 - x0).abs() / 2.0).max(40.0);
            cr.move_to(x0, y0);
            cr.curve_to(x0 + dx, y0, x3 - dx, y3, x3, y3);
        }
        rgb(cr, 0x8a94a6);
        cr.set_line_width(1.5 / z);
        cr.stroke()?;

        let draw_title = 10.0 * z >= 4.0;
        let draw_body = 9.0 * z >= 4.5;
        self.drawn = 0;
        for i in 0..n {
            let nd = &self.nodes[i];
            let (x, y, w, h) = (nd.x, nd.y, nd.w, nd.h);
            if outside(x, y, x + w, y + h) {
                continue;
            }
            self.drawn += 1;
            let r = RADIUS.min(w / 2.0).min(h / 2.0);
            cr.new_sub_path();
            cr.arc(x + w - r, y + r, r, -90f64.to_radians(), 0.0);
            cr.arc(x + w - r, y + h - r, r, 0.0, 90f64.to_radians());
            cr.arc(x + r, y + h - r, r, 90f64.to_radians(), 180f64.to_radians());
            cr.arc(x + r, y + r, r, 180f64.to_radians(), 270f64.to_radians());
            cr.close_path();
            rgb(cr, nd.color);
            cr.fill_preserve()?;
            if nd.selected {
                rgb(cr, 0x2563eb);
                cr.set_line_width(2.0 / z);
            } else {
                rgb(cr, 0xc5cbd6);
                cr.set_line_width(1.0 / z);
            }
            cr.stroke()?;

            if draw_title {
                cr.save()?;
                cr.rectangle(x, y, w, h);
                cr.clip();
                let (title, body) = self.layouts(i);
                rgb(cr, 0x1f2937);
                cr.move_to(x + PAD, y + PAD);
                pangocairo::functions::show_layout(cr, title);
                if draw_body {
                    rgb(cr, 0x4b5563);
                    cr.move_to(x + PAD, y + PAD + title.size().1 as f64 / pango::SCALE as f64);
                    pangocairo::functions::show_layout(cr, body);
                }
                cr.restore()?;
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn node_and_background_colors() {
        let mut scene = Scene::default();
        scene.set_nodes(vec![Node {
            x: 20.0, y: 20.0, w: 160.0, h: 160.0,
            title: "T".into(), body: String::new(), color: 0xaabbcc, selected: false,
        }]);
        let mut px = vec![0u32; 200 * 200];
        unsafe { scene.render(px.as_mut_ptr(), 200, 200, View { x: 0.0, y: 0.0, zoom: 1.0 }) }.unwrap();
        assert_eq!(px[150 * 200 + 100], 0xffaabbcc);
        assert_eq!(px[5 * 200 + 5], 0xfff6f7f9);
        assert_eq!(scene.drawn, 1);
    }
}
