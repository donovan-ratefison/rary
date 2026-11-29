//! Fast antialiased strokes of thin curves (the edges). Cairo fills a stroke with a scan
//! converter that costs about 15 sample rows for each pixel row of each polygon edge, so a
//! board with many long edges spends most of its frame there. This module flattens each
//! curve into short segments, walks each segment one pixel column (or row) at a time, gives
//! the few pixels across the line the coverage of their distance to the line, keeps the
//! largest coverage of each pixel in an A8 mask, and paints the mask with one Cairo call.
//! The ends are butt ends, as in the Cairo stroke. A frame with long edges walks the mask
//! in bands of rows on several threads.

use cairo::{Context, Format, ImageSurface};

/// An A8 coverage mask of the canvas size. It is empty (all zero) between two `paint` calls.
pub struct Mask {
    buf: Vec<u8>,
    w: i32,
    h: i32,
    stride: i32,
    /// Tiles of TILE x TILE pixels that have a coverage, row by row, and their count in x.
    /// `paint` paints and empties only these tiles: few short edges cost little.
    tiles: Vec<bool>,
    tw: i32,
    /// The segments of the curves since the last `paint`: [AX AY BX BY HW].
    segs: Vec<[f64; 5]>,
}

/// The rows Y0 to Y1 (excluded) of a mask, with their tiles.
struct Band<'a> {
    buf: &'a mut [u8],
    tiles: &'a mut [bool],
    y0: i32,
    y1: i32,
}

/// A frame walks the mask on one more thread for each 20000 pixel columns of its edges
/// (about 0.4 ms of walk on one thread), up to 4 threads.
const WORK_PER_THREAD: f64 = 20000.0;

/// Side of a tile of the mask in pixels: a power of 2, larger than a stroke is wide.
const TILE: i32 = 32;

/// Largest distance in pixels from a curve to the chord of one flattened segment.
const FLAT_PX: f64 = 0.1;

impl Mask {
    pub fn new(w: i32, h: i32) -> Mask {
        let stride = Format::A8.stride_for_width(w as u32).expect("A8 stride");
        let (tw, th) = ((w + TILE - 1) / TILE, (h + TILE - 1) / TILE);
        Mask { buf: vec![0; (stride * h) as usize], w, h, stride, tiles: vec![false; (tw * th) as usize], tw, segs: Vec::new() }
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
            self.segs.push([prev.0, prev.1, q.0, q.1, hw]);
            prev = q;
        }
    }

    /// Adds the segment A B with a line width of 2 HW pixels now.
    #[cfg(test)]
    fn segment(&mut self, a: (f64, f64), b: (f64, f64), hw: f64) {
        let (w, h, stride, tw) = (self.w, self.h, self.stride, self.tw);
        segment(&mut Band { buf: &mut self.buf, tiles: &mut self.tiles, y0: 0, y1: h }, w, stride, tw, a, b, hw);
    }

    /// Walks the segments of the curves into the mask. Much work goes to bands of rows on
    /// several threads: each band walks all segments, but only in its rows.
    fn walk(&mut self) {
        let work: f64 = self.segs.iter().map(|s| (s[2] - s[0]).abs().max((s[3] - s[1]).abs())).sum();
        let cpus = std::thread::available_parallelism().map_or(1, |n| n.get());
        self.walk_in(((work / WORK_PER_THREAD) as usize).clamp(1, cpus.min(4)));
    }

    /// Walks the segments in N bands of rows, on N threads.
    fn walk_in(&mut self, n: usize) {
        // A band has a multiple of TILE rows: its tiles are its own.
        let rows = ((self.h as usize).div_ceil(n)).div_ceil(TILE as usize) * TILE as usize;
        let (w, h, stride, tw) = (self.w, self.h, self.stride, self.tw);
        let mut bands: Vec<Band> = self
            .buf
            .chunks_mut(rows * stride as usize)
            .zip(self.tiles.chunks_mut(rows / TILE as usize * tw as usize))
            .enumerate()
            .map(|(k, (buf, tiles))| Band { buf, tiles, y0: (k * rows) as i32, y1: (((k + 1) * rows) as i32).min(h) })
            .collect();
        // The segments of each band: the ones that cross its rows.
        let last = bands.len().saturating_sub(1);
        let mut lists: Vec<Vec<&[f64; 5]>> = vec![Vec::new(); bands.len()];
        for s in &self.segs {
            let pad = s[4] + 2.0;
            let band = |y: f64| ((y / rows as f64).floor().max(0.0) as usize).min(last);
            for list in &mut lists[band(s[1].min(s[3]) - pad)..=band(s[1].max(s[3]) + pad)] {
                list.push(s);
            }
        }
        let walk = |band: &mut Band, list: &[&[f64; 5]]| {
            for s in list {
                segment(band, w, stride, tw, (s[0], s[1]), (s[2], s[3]), s[4]);
            }
        };
        let mut jobs = bands.iter_mut().zip(&lists);
        if let Some((first, list)) = jobs.next() {
            std::thread::scope(|sc| {
                for (band, list) in jobs {
                    sc.spawn(|| walk(band, list));
                }
                walk(first, list);
            });
        }
        self.segs.clear();
    }

    /// Paints the mask on CR with the color R G B and opacity A, then empties the mask.
    /// Only the tiles with a coverage take part: a run of tiles in a tile row is one rectangle.
    pub fn paint(&mut self, cr: &Context, (r, g, b, a): (f64, f64, f64, f64)) -> Result<(), cairo::Error> {
        self.walk();
        let runs = self.runs();
        if runs.is_empty() {
            return Ok(());
        }
        cr.save()?;
        cr.identity_matrix();
        for &[x0, y0, x1, y1] in &runs {
            cr.rectangle(x0 as f64, y0 as f64, (x1 - x0) as f64, (y1 - y0) as f64);
        }
        cr.clip();
        cr.set_source_rgba(r, g, b, a);
        {
            // SAFETY: the buffer has stride * h bytes and lives until the surface is finished.
            let s = unsafe { ImageSurface::create_for_data_unsafe(self.buf.as_mut_ptr(), Format::A8, self.w, self.h, self.stride)? };
            cr.mask_surface(&s, 0.0, 0.0)?;
            s.finish();
        }
        cr.restore()?;
        for [x0, y0, x1, y1] in runs {
            for y in y0..y1 {
                let row = (y * self.stride) as usize;
                self.buf[row + x0 as usize..row + x1 as usize].fill(0);
            }
        }
        self.tiles.fill(false);
        Ok(())
    }

    /// The runs of marked tiles as pixel rectangles [X0 Y0 X1 Y1), cut to the canvas.
    fn runs(&self) -> Vec<[i32; 4]> {
        let mut out = Vec::new();
        for (ty, row) in self.tiles.chunks(self.tw as usize).enumerate() {
            let y0 = ty as i32 * TILE;
            let mut tx = 0;
            while tx < row.len() {
                if !row[tx] {
                    tx += 1;
                    continue;
                }
                let start = tx;
                while tx < row.len() && row[tx] {
                    tx += 1;
                }
                out.push([start as i32 * TILE, y0, (tx as i32 * TILE).min(self.w), (y0 + TILE).min(self.h)]);
            }
        }
        out
    }
}

/// Adds the segment A B with a line width of 2 HW pixels to the rows of BAND. W, STRIDE
/// and TW are the sizes of the whole mask. The walk goes along the major axis of the
/// segment, one pixel column (or row) at a time, from A included to B excluded, so that two
/// segments of a curve do not cover the same column twice. A pixel gets the coverage
/// HW + 0.5 - D (clamped to 0..1), where D is the distance from its center to the line.
#[allow(clippy::too_many_arguments)]
fn segment(band: &mut Band, w: i32, stride: i32, tw: i32, a: (f64, f64), b: (f64, f64), hw: f64) {
    let (dx, dy) = (b.0 - a.0, b.1 - a.1);
    let len = (dx * dx + dy * dy).sqrt();
    if len < 1e-9 {
        return;
    }
    let r = hw + 0.5;
    // Major axis first: (major, minor) coordinates. The rows of the band limit the major
    // range of a steep segment (major Y), and the minor range of a flat one (major X).
    let flip = dy.abs() > dx.abs();
    let swap = |p: (f64, f64)| if flip { (p.1, p.0) } else { p };
    let (a, b) = (swap(a), swap(b));
    let ((lo, hi), (n_lo, n_hi)) = if flip { ((band.y0, band.y1), (0, w)) } else { ((0, w), (band.y0, band.y1)) };
    let (a, b) = if a.0 <= b.0 { (a, b) } else { (b, a) };
    let k = (b.1 - a.1) / (b.0 - a.0);
    // Distance to the line = minor distance * COS. Minor half extent of the stroke: R / COS.
    let cos = (b.0 - a.0) / len;
    let half = r / cos;
    let mut m0 = ((a.0 - 0.5).ceil() as i32).max(lo);
    let mut m1 = ((b.0 - 0.5).ceil() as i32).min(hi);
    if m0 >= m1 || a.1.min(b.1) - half > n_hi as f64 || a.1.max(b.1) + half < n_lo as f64 {
        return;
    }
    if !flip && k != 0.0 {
        // Only the columns whose line is near the rows of the band, with one column more.
        let at = |c: f64| a.0 - 0.5 + (c - a.1) / k;
        let (e0, e1) = (at(n_lo as f64 - half - 1.0), at(n_hi as f64 + half + 1.0));
        m0 = m0.max((e0.min(e1).floor() as i32).saturating_sub(1));
        m1 = m1.min((e0.max(e1).ceil() as i32).saturating_add(1));
    }
    let ty0 = band.y0 / TILE;
    for m in m0..m1 {
        let c = a.1 + (m as f64 + 0.5 - a.0) * k;
        let n0 = ((c - half - 0.5).ceil() as i32).max(n_lo);
        let n1 = ((c + half - 0.5).floor() as i32).min(n_hi - 1);
        if n0 > n1 {
            continue;
        }
        for n in n0..=n1 {
            let cov = r - (n as f64 + 0.5 - c).abs() * cos;
            if cov > 0.0 {
                let (x, y) = if flip { (n, m) } else { (m, n) };
                let v = (cov.min(1.0) * 255.0 + 0.5) as u8;
                let p = &mut band.buf[((y - band.y0) * stride + x) as usize];
                *p = (*p).max(v);
            }
        }
        for t in n0 / TILE..=n1 / TILE {
            let (tx, ty) = if flip { (t, m / TILE) } else { (m / TILE, t) };
            band.tiles[((ty - ty0) * tw + tx) as usize] = true;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sum(m: &Mask) -> f64 {
        m.buf.iter().map(|&v| v as f64 / 255.0).sum()
    }

    #[test]
    fn coverage_of_a_flat_line() {
        let mut m = Mask::new(40, 20);
        m.segment((5.0, 10.5), (35.0, 10.5), 1.0);
        let at = |x: i32, y: i32| m.buf[(y * m.stride + x) as usize];
        // Width 2: the middle row is covered, the rows next to it half, the next ones not.
        assert_eq!((at(20, 10), at(20, 9), at(20, 11), at(20, 8), at(20, 12)), (255, 128, 128, 0, 0));
        // Butt ends: from the pixel of A to the pixel before B.
        assert_eq!((at(4, 10), at(5, 10), at(34, 10), at(35, 10)), (0, 255, 255, 0));
        assert_eq!(m.runs(), vec![[0, 0, 40, 20]]);
    }

    #[test]
    fn coverage_follows_the_length_and_the_width() {
        // A curve and a steep line: the coverage sum is the stroke area within 3 %.
        let mut m = Mask::new(300, 300);
        let p = [(20.0, 20.0), (200.0, 20.0), (100.0, 280.0), (280.0, 280.0)];
        m.curve(&p, 0.875);
        m.walk();
        let len: f64 = (0..1000)
            .map(|k| {
                let b = |t: f64| {
                    let u = 1.0 - t;
                    let w = [u * u * u, 3.0 * u * u * t, 3.0 * u * t * t, t * t * t];
                    (w.iter().zip(&p).map(|(w, q)| w * q.0).sum::<f64>(), w.iter().zip(&p).map(|(w, q)| w * q.1).sum::<f64>())
                };
                let (a, c) = (b(k as f64 / 1000.0), b((k + 1) as f64 / 1000.0));
                ((c.0 - a.0).powi(2) + (c.1 - a.1).powi(2)).sqrt()
            })
            .sum();
        let area = len * 1.75;
        assert!((sum(&m) - area).abs() < 0.03 * area, "{} vs {area}", sum(&m));
        let mut m = Mask::new(100, 100);
        m.segment((50.3, 2.0), (55.1, 98.0), 0.875);
        let len = (4.8f64.powi(2) + 96.0f64.powi(2)).sqrt();
        assert!((sum(&m) - len * 1.75).abs() < 0.03 * len * 1.75);
    }

    #[test]
    fn paint_empties_the_mask_and_clips_to_the_canvas() {
        let mut m = Mask::new(64, 32);
        // A segment partly outside the canvas, and one fully outside.
        m.segment((-50.0, -10.0), (40.0, 20.0), 1.0);
        m.segment((-50.0, 100.0), (-10.0, 120.0), 1.0);
        let img = ImageSurface::create(Format::ARgb32, 64, 32).unwrap();
        let cr = Context::new(&img).unwrap();
        cr.set_source_rgb(1.0, 1.0, 1.0);
        cr.paint().unwrap();
        m.paint(&cr, (1.0, 0.0, 0.0, 1.0)).unwrap();
        assert!(m.buf.iter().all(|&v| v == 0));
        assert!(m.runs().is_empty());
        drop(cr);
        let mut img = img;
        let data = img.data().unwrap();
        // Some pixels are red, and the corner far from the line stays white.
        let px = |x: usize, y: usize| u32::from_ne_bytes(data[(y * 64 + x) * 4..][..4].try_into().unwrap());
        assert!((0..64).any(|x| (0..32).any(|y| px(x, y) == 0xffff0000)));
        assert_eq!(px(63, 0), 0xffffffff);
    }

    #[test]
    fn only_touched_tiles_are_painted() {
        let mut m = Mask::new(200, 100);
        // A short line in the tile (1, 1) and a long one along the tile row 2.
        m.segment((40.0, 40.5), (50.0, 40.5), 1.0);
        m.segment((10.0, 70.5), (150.0, 70.5), 1.0);
        assert_eq!(m.runs(), vec![[32, 32, 64, 64], [0, 64, 160, 96]]);
    }

    #[test]
    fn bands_make_the_same_mask() {
        // Curves in all directions, in and out of the canvas, thin and thick.
        let mut seed = 7u64;
        let mut rnd = |scale: f64| {
            seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
            (seed >> 11) as f64 / (1u64 << 53) as f64 * scale - scale * 0.1
        };
        let mut curves: Vec<([(f64, f64); 4], f64)> =
            (0..300).map(|_| ([(rnd(1915.0), rnd(988.0)), (rnd(1915.0), rnd(988.0)), (rnd(1915.0), rnd(988.0)), (rnd(1915.0), rnd(988.0))], 0.5 + rnd(3.0).abs())).collect();
        // Nearly flat lines: a slope near 0 gives far ends of the column range.
        curves.push(([(10.0, 300.2), (500.0, 300.2), (900.0, 300.3), (1800.0, 300.3)], 1.0));
        curves.push(([(10.0, 600.0), (500.0, 600.0), (900.0, 600.0), (1800.0, 600.000001)], 1.0));
        let mask = |n: usize| {
            let mut m = Mask::new(1915, 988);
            for (p, hw) in &curves {
                m.curve(p, *hw);
            }
            m.walk_in(n);
            m
        };
        let one = mask(1);
        assert!(one.buf.iter().any(|&v| v > 0));
        // The nearly flat lines are there.
        assert!(one.buf[(300 * one.stride + 1000) as usize] > 200 && one.buf[(600 * one.stride + 1000) as usize] > 100);
        for n in [2, 3, 4] {
            let m = mask(n);
            assert!(m.buf == one.buf, "{n} bands");
            assert!(m.tiles == one.tiles, "{n} bands");
        }
    }
}
