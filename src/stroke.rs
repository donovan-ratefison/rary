//! Fast antialiased strokes of thin curves (the edges). Cairo fills a stroke with a scan
//! converter that costs about 15 sample rows for each pixel row of each polygon edge, so a
//! board with many long edges spends most of its frame there. This module flattens each
//! curve into short segments, gives each pixel near a segment the coverage of its distance
//! to the segment, keeps the largest coverage of each pixel in an A8 mask, and paints the
//! mask with one Cairo call. The segments of a curve join with round joins and the ends are
//! round. Each pixel row of a segment costs only the pixels in the stroke.

use cairo::{Context, Format, ImageSurface};

/// An A8 coverage mask of the canvas size. It is empty (all zero) between two `paint` calls.
pub struct Mask {
    buf: Vec<u8>,
    w: i32,
    h: i32,
    stride: i32,
    /// Pixels with a coverage: [X0 Y0 X1 Y1), empty when X0 >= X1.
    bbox: [i32; 4],
}

/// Largest distance in pixels from a curve to the chord of one flattened segment.
const FLAT_PX: f64 = 0.1;

impl Mask {
    pub fn new(w: i32, h: i32) -> Mask {
        let stride = Format::A8.stride_for_width(w as u32).expect("A8 stride");
        Mask { buf: vec![0; (stride * h) as usize], w, h, stride, bbox: [i32::MAX, i32::MAX, 0, 0] }
    }

    pub fn size(&self) -> (i32, i32) {
        (self.w, self.h)
    }

    /// Adds the cubic Bezier curve P (pixel coordinates) with a line width of 2 HW pixels.
    pub fn curve(&mut self, p: &[(f64, f64); 4], hw: f64) {
        // A cubic with n segments is at most |d2| / (8 n^2) from its chords, where d2 is the
        // largest second difference of the control points times 6 (de Casteljau bound).
        let d2 = |a: (f64, f64), b: (f64, f64), c: (f64, f64)| ((a.0 - 2.0 * b.0 + c.0).powi(2) + (a.1 - 2.0 * b.1 + c.1).powi(2)).sqrt();
        let dd = 6.0 * d2(p[0], p[1], p[2]).max(d2(p[1], p[2], p[3]));
        let n = (dd / (8.0 * FLAT_PX)).sqrt().ceil().clamp(1.0, 256.0) as usize;
        let mut prev = p[0];
        for k in 1..=n {
            let t = k as f64 / n as f64;
            let u = 1.0 - t;
            let (a, b, c, d) = (u * u * u, 3.0 * u * u * t, 3.0 * u * t * t, t * t * t);
            let q = (a * p[0].0 + b * p[1].0 + c * p[2].0 + d * p[3].0, a * p[0].1 + b * p[1].1 + c * p[2].1 + d * p[3].1);
            self.segment(prev, q, hw);
            prev = q;
        }
    }

    /// Adds the segment A B with a line width of 2 HW pixels. A pixel gets the coverage
    /// HW + 0.5 - D (clamped to 0..1), where D is the distance from its center to the segment.
    fn segment(&mut self, a: (f64, f64), b: (f64, f64), hw: f64) {
        let r = hw + 0.5;
        let y0 = ((a.1.min(b.1) - r).floor() as i32).max(0);
        let y1 = ((a.1.max(b.1) + r).ceil() as i32).min(self.h);
        if y0 >= y1 || a.0.min(b.0) - r > self.w as f64 || a.0.max(b.0) + r < 0.0 {
            return;
        }
        let (dx, dy) = (b.0 - a.0, b.1 - a.1);
        let l2 = dx * dx + dy * dy;
        let inv = if l2 > 0.0 { 1.0 / l2 } else { 0.0 };
        // Pixels nearer than INNER to the segment are fully covered.
        let (r2, inner) = (r * r, (r - 1.0).max(0.0).powi(2));
        let (xmin, xmax) = (a.0.min(b.0) - r, a.0.max(b.0) + r);
        // Along a row, x on the segment at the height Y, for a segment that is not flat.
        let slope = if dy.abs() > 1e-9 { dx / dy } else { 0.0 };
        // Half width in x of the band of the stroke along a row: R / |sin| of the angle.
        let half = if dy.abs() > 1e-9 { r * l2.sqrt() / dy.abs() } else { f64::INFINITY };
        for y in y0..y1 {
            let yc = y as f64 + 0.5;
            // A conservative x range: the band around the line, cut to the box of the stroke.
            let (lo, hi) = match dy.abs() > 1e-9 {
                true => {
                    let xc = a.0 + (yc - a.1) * slope;
                    ((xc - half).max(xmin), (xc + half).min(xmax))
                }
                false => (xmin, xmax),
            };
            let x0 = ((lo - 0.5).ceil() as i32).max(0);
            let x1 = ((hi - 0.5).floor() as i32).min(self.w - 1);
            if x0 > x1 {
                continue;
            }
            let row = &mut self.buf[(y * self.stride) as usize..][..self.w as usize];
            let ey = yc - a.1;
            let mut covered = false;
            for x in x0..=x1 {
                let ex = x as f64 + 0.5 - a.0;
                let t = ((ex * dx + ey * dy) * inv).clamp(0.0, 1.0);
                let d2 = (ex - t * dx).powi(2) + (ey - t * dy).powi(2);
                if d2 >= r2 {
                    continue;
                }
                let v = if d2 <= inner { 255 } else { ((r - d2.sqrt()).min(1.0) * 255.0 + 0.5) as u8 };
                let p = &mut row[x as usize];
                *p = (*p).max(v);
                covered = true;
            }
            if covered {
                let bb = &mut self.bbox;
                *bb = [bb[0].min(x0), bb[1].min(y), bb[2].max(x1 + 1), bb[3].max(y + 1)];
            }
        }
    }

    /// Paints the mask on CR with the color R G B and opacity A, then empties the mask.
    pub fn paint(&mut self, cr: &Context, (r, g, b, a): (f64, f64, f64, f64)) -> Result<(), cairo::Error> {
        let [x0, y0, x1, y1] = self.bbox;
        if x0 >= x1 {
            return Ok(());
        }
        cr.save()?;
        cr.identity_matrix();
        cr.rectangle(x0 as f64, y0 as f64, (x1 - x0) as f64, (y1 - y0) as f64);
        cr.clip();
        cr.set_source_rgba(r, g, b, a);
        {
            // SAFETY: the buffer has stride * h bytes and lives until the surface is finished.
            let s = unsafe { ImageSurface::create_for_data_unsafe(self.buf.as_mut_ptr(), Format::A8, self.w, self.h, self.stride)? };
            cr.mask_surface(&s, 0.0, 0.0)?;
            s.finish();
        }
        cr.restore()?;
        for y in y0..y1 {
            let row = (y * self.stride) as usize;
            self.buf[row + x0 as usize..row + x1 as usize].fill(0);
        }
        self.bbox = [i32::MAX, i32::MAX, 0, 0];
        Ok(())
    }
}
