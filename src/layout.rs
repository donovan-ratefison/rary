//! The force layout of `rary-layout` (docs/module-api.md, "Layout").
//!
//! The step uses the integer math of the Elisp step: positions and
//! velocities in 1/256 world unit, the same repulsion, springs, gravity,
//! friction and speed limit. Only the repulsion of far nodes changes: a
//! quadtree gives it from the center of mass of a far cell (Barnes-Hut), so a
//! step costs about n log n, not n^2. The overlap pass is the pass of
//! `rary--separate`.

use std::collections::HashMap;

/// A far cell acts as one node when its size is less than THETA times its distance.
const THETA: f64 = 0.7;
/// A quadtree leaf holds at most this many nodes.
const LEAF: usize = 8;

struct Link {
    i: usize,
    j: usize,
    rest: i64,
    div: i64,
}

/// A quadtree cell. The box is the box of the node centers in the cell.
struct Cell {
    x0: i64,
    y0: i64,
    x1: i64,
    y1: i64,
    /// Center of mass.
    mx: i64,
    my: i64,
    /// Node count.
    m: i64,
    /// Largest half sizes with half the gap.
    bw: i64,
    bh: i64,
    /// Children in `cells`, or the range of `order` for a leaf.
    kids: [u32; 4],
    lo: u32,
    hi: u32,
}

const NONE: u32 = u32::MAX;

pub struct Layout {
    /// Node IDs in the order of `rary-core-layout-start`.
    pub ids: Vec<String>,
    pub free: Vec<bool>,
    /// Half sizes in world units.
    hw: Vec<f64>,
    hh: Vec<f64>,
    // Centers, half sizes, half sizes with half the gap, velocities: 1/256 unit.
    px: Vec<i64>,
    py: Vec<i64>,
    pw: Vec<i64>,
    ph: Vec<i64>,
    bw: Vec<i64>,
    bh: Vec<i64>,
    vx: Vec<i64>,
    vy: Vec<i64>,
    degree: Vec<i64>,
    links: Vec<Link>,
    /// Gravity center.
    gx: i64,
    gy: i64,
    gap: f64,
    pub steps: u32,
    pub step: u32,
    /// THETA, or 0 for the exact push of all pairs.
    pub theta: f64,
    cells: Vec<Cell>,
    order: Vec<usize>,
}

/// Round half to even, as `round` in Emacs Lisp.
fn fix(v: f64) -> i64 {
    v.round_ties_even() as i64
}

/// The push of node I on node J, as in the pair loop of `rary-layout`.
/// The caller gives the pair with I before J in the node order.
#[inline]
#[allow(clippy::too_many_arguments)]
fn push(c: i64, xi: i64, yi: i64, wi: i64, hi: i64, xj: i64, yj: i64, wj: i64, hj: i64) -> (i64, i64) {
    let (dx, dy) = (xj - xi, yj - yi);
    // Saturate: Emacs Lisp goes to bignums, and a far pair pushes 0 in both.
    let d2 = dx.saturating_mul(dx).saturating_add(dy.saturating_mul(dy)).max(65536);
    let mut rx = 16 * (c.saturating_mul(dx) / d2);
    let mut ry = 16 * (c.saturating_mul(dy) / d2);
    let ox = wi + wj - dx.abs();
    let oy = hi + hj - dy.abs();
    if ox > 0 && oy > 0 {
        if ox < oy {
            rx += if dx < 0 { -(ox / 4) } else { ox / 4 };
        } else {
            ry += if dy < 0 { -(oy / 4) } else { oy / 4 };
        }
    }
    (rx, ry)
}

impl Layout {
    /// BOXES are [X Y W H] of each node, FREE the moving nodes, LINKS the
    /// edges as index pairs (I different from J), GAP the gap between two
    /// cards in world units, STEPS the step count.
    pub fn new(ids: Vec<String>, boxes: &[[f64; 4]], free: Vec<bool>, links: &[(usize, usize)], gap: f64, steps: u32) -> Layout {
        let n = boxes.len();
        let hw: Vec<f64> = boxes.iter().map(|b| b[2] / 2.0).collect();
        let hh: Vec<f64> = boxes.iter().map(|b| b[3] / 2.0).collect();
        let cx: Vec<f64> = boxes.iter().map(|b| b[0] + b[2] / 2.0).collect();
        let cy: Vec<f64> = boxes.iter().map(|b| b[1] + b[3] / 2.0).collect();
        let count = free.iter().filter(|f| **f).count().max(1) as f64;
        let mean = |c: &[f64]| (0..n).filter(|&i| free[i]).map(|i| c[i]).fold(0.0, |a, b| a + b) / count;
        let mut degree = vec![0i64; n];
        for &(i, j) in links {
            degree[i] += 1;
            degree[j] += 1;
        }
        let links = links
            .iter()
            .map(|&(i, j)| Link {
                i,
                j,
                rest: fix(256.0 * (60.0 + (hw[i] + hh[i] + hw[j] + hh[j]) / 1.5)),
                div: 1048576 * degree[i].min(degree[j]) * (degree[i] + degree[j]),
            })
            .collect();
        let s = |v: &[f64], add: f64| v.iter().map(|x| fix(256.0 * (x + add))).collect::<Vec<_>>();
        Layout {
            ids,
            px: s(&cx, 0.0),
            py: s(&cy, 0.0),
            pw: s(&hw, 0.0),
            ph: s(&hh, 0.0),
            bw: s(&hw, gap / 2.0),
            bh: s(&hh, gap / 2.0),
            vx: vec![0; n],
            vy: vec![0; n],
            gx: fix(256.0 * mean(&cx)),
            gy: fix(256.0 * mean(&cy)),
            free,
            hw,
            hh,
            degree,
            links,
            gap,
            steps,
            step: 0,
            theta: THETA,
            cells: Vec::new(),
            order: (0..n).collect(),
        }
    }

    /// The top left corner of node I in world units.
    pub fn corner(&self, i: usize) -> (f64, f64) {
        ((self.px[i] - self.pw[i]) as f64 / 256.0, (self.py[i] - self.ph[i]) as f64 / 256.0)
    }

    /// Run one step. Return false when all steps ran.
    pub fn step(&mut self) -> bool {
        if self.step >= self.steps {
            return false;
        }
        let alpha = 0.001f64.powf(self.step as f64 / self.steps as f64);
        self.forces(alpha);
        self.step += 1;
        true
    }

    fn forces(&mut self, alpha: f64) {
        let n = self.px.len();
        let c = fix(4000.0 * 4096.0 * alpha);
        let a = fix(0.7 * 1048576.0 * alpha);
        let g = fix(0.05 * 1048576.0 * alpha);
        self.build();
        // Repulsion and collision.
        for i in 0..n {
            let (fx, fy) = self.repulsion(i, c);
            self.vx[i] += fx;
            self.vy[i] += fy;
        }
        // Springs on the edges, in order: a spring sees the pulls before it.
        for l in &self.links {
            let (i, j) = (l.i, l.j);
            let dx = (self.px[j] + self.vx[j]) - (self.px[i] + self.vx[i]);
            let dy = (self.py[j] + self.vy[j]) - (self.py[i] + self.vy[i]);
            let d = ((dx as f64 * dx as f64 + dy as f64 * dy as f64).sqrt() as i64).max(256);
            let k = (d - l.rest) as i128 * a as i128 / d as i128;
            let (kx, ky) = (dx as i128 * k, dy as i128 * k);
            let (di, dj, div) = (self.degree[i] as i128, self.degree[j] as i128, l.div as i128);
            self.vx[j] -= (kx * di / div) as i64;
            self.vy[j] -= (ky * di / div) as i64;
            self.vx[i] += (kx * dj / div) as i64;
            self.vy[i] += (ky * dj / div) as i64;
        }
        // Gravity, friction and motion. A step moves 80 units at most.
        for i in 0..n {
            if !self.free[i] {
                self.vx[i] = 0;
                self.vy[i] = 0;
                continue;
            }
            let mut ux = 3 * (self.vx[i] + (self.gx - self.px[i]) * g / 1048576) / 5;
            let mut uy = 3 * (self.vy[i] + (self.gy - self.py[i]) * g / 1048576) / 5;
            let s2 = ux as i128 * ux as i128 + uy as i128 * uy as i128;
            if s2 > 20480 * 20480 {
                let sp = (s2 as f64).sqrt() as i128;
                ux = (ux as i128 * 20480 / sp) as i64;
                uy = (uy as i128 * 20480 / sp) as i64;
            }
            self.vx[i] = ux;
            self.vy[i] = uy;
            self.px[i] += ux;
            self.py[i] += uy;
        }
    }

    /// Build the quadtree of the current centers.
    fn build(&mut self) {
        self.cells.clear();
        let n = self.px.len();
        if n > 0 {
            self.cell(0, n, 0);
        }
    }

    /// Add the cell of `order[lo..hi]` and its children. Return its index.
    fn cell(&mut self, lo: usize, hi: usize, depth: u32) -> u32 {
        let (mut x0, mut y0, mut x1, mut y1) = (i64::MAX, i64::MAX, i64::MIN, i64::MIN);
        let (mut sx, mut sy, mut bw, mut bh) = (0i128, 0i128, 0, 0);
        for &k in &self.order[lo..hi] {
            let (x, y) = (self.px[k], self.py[k]);
            x0 = x0.min(x);
            y0 = y0.min(y);
            x1 = x1.max(x);
            y1 = y1.max(y);
            sx += x as i128;
            sy += y as i128;
            bw = bw.max(self.bw[k]);
            bh = bh.max(self.bh[k]);
        }
        let m = (hi - lo) as i64;
        let at = self.cells.len() as u32;
        self.cells.push(Cell {
            x0,
            y0,
            x1,
            y1,
            mx: (sx / m as i128) as i64,
            my: (sy / m as i128) as i64,
            m,
            bw,
            bh,
            kids: [NONE; 4],
            lo: lo as u32,
            hi: hi as u32,
        });
        // Nodes on one point, or a deep tree: a leaf.
        if hi - lo <= LEAF || depth > 48 || (x0 == x1 && y0 == y1) {
            return at;
        }
        let (mx, my) = (x0 + (x1 - x0) / 2, y0 + (y1 - y0) / 2);
        let quad = |px: &[i64], py: &[i64], k: usize| (px[k] > mx) as usize + 2 * (py[k] > my) as usize;
        let (px, py) = (&self.px, &self.py);
        self.order[lo..hi].sort_unstable_by_key(|&k| quad(px, py, k));
        let mut start = lo;
        for q in 0..4 {
            let mut end = start;
            while end < hi && quad(&self.px, &self.py, self.order[end]) == q {
                end += 1;
            }
            if end > start {
                let kid = self.cell(start, end, depth + 1);
                self.cells[at as usize].kids[q] = kid;
            }
            start = end;
        }
        at
    }

    /// The repulsion and collision push on node I.
    fn repulsion(&self, i: usize, c: i64) -> (i64, i64) {
        let (xi, yi, wi, hi) = (self.px[i], self.py[i], self.bw[i], self.bh[i]);
        let (mut fx, mut fy) = (0i64, 0i64);
        let mut stack = vec![0u32];
        let cf = c as f64;
        while let Some(k) = stack.pop() {
            let cell = &self.cells[k as usize];
            // Distance from node I to the box of the cell, on each axis.
            let ex = (cell.x0 - xi).max(xi - cell.x1).max(0);
            let ey = (cell.y0 - yi).max(yi - cell.y1).max(0);
            let touch = ex < wi + cell.bw && ey < hi + cell.bh;
            if !touch {
                // Past the distance C, a pair pushes 0 (the Elisp step truncates).
                let e2 = (ex as f64) * (ex as f64) + (ey as f64) * (ey as f64);
                if e2 > cf * cf {
                    continue;
                }
                let (dx, dy) = ((cell.mx - xi) as f64, (cell.my - yi) as f64);
                let d2 = (dx * dx + dy * dy).max(65536.0);
                let size = (cell.x1 - cell.x0).max(cell.y1 - cell.y0) as f64;
                if size * size < self.theta * self.theta * d2 {
                    // As M nodes at the center of mass. A pair push is
                    // truncated: on average it loses half a step.
                    let t = |q: f64| q.signum() * (q.abs() - 0.5).max(0.0);
                    fx -= (cell.m as f64 * 16.0 * t(cf * dx / d2)) as i64;
                    fy -= (cell.m as f64 * 16.0 * t(cf * dy / d2)) as i64;
                    continue;
                }
            }
            if cell.kids == [NONE; 4] {
                for &j in &self.order[cell.lo as usize..cell.hi as usize] {
                    if j < i {
                        let (rx, ry) = push(c, self.px[j], self.py[j], self.bw[j], self.bh[j], xi, yi, wi, hi);
                        fx += rx;
                        fy += ry;
                    } else if j > i {
                        let (rx, ry) = push(c, xi, yi, wi, hi, self.px[j], self.py[j], self.bw[j], self.bh[j]);
                        fx -= rx;
                        fy -= ry;
                    }
                }
            } else {
                stack.extend(cell.kids.iter().copied().filter(|&q| q != NONE));
            }
        }
        (fx, fy)
    }

    /// The top left corners after the overlap pass: no two boxes overlap.
    pub fn separate(&self) -> Vec<(f64, f64)> {
        let n = self.px.len();
        let mut cx: Vec<f64> = self.px.iter().map(|&p| p as f64 / 256.0).collect();
        let mut cy: Vec<f64> = self.py.iter().map(|&p| p as f64 / 256.0).collect();
        separate(&mut cx, &mut cy, &self.hw, &self.hh, &self.free, self.gap / 2.0);
        (0..n).map(|i| (cx[i] - self.hw[i], cy[i] - self.hh[i])).collect()
    }
}

/// The pass of `rary--separate`: push apart the overlapping boxes until no
/// two overlap, at most 200 passes. CX, CY are the centers, HW, HH the half
/// sizes. A fixed node does not move. A box is compared only with the boxes
/// of the 9 grid cells around its cell.
pub fn separate(cx: &mut [f64], cy: &mut [f64], hw: &[f64], hh: &[f64], free: &[bool], gap: f64) {
    let n = cx.len();
    let sw = gap + 2.0 * hw.iter().fold(1.0f64, |a, &b| a.max(b));
    let sh = gap + 2.0 * hh.iter().fold(1.0f64, |a, &b| a.max(b));
    let key = |gx: i64, gy: i64| gx.wrapping_mul(1000003).wrapping_add(gy);
    let at = |x: f64, y: f64| ((x / sw).floor() as i64, (y / sh).floor() as i64);
    let mut grid: HashMap<i64, Vec<usize>> = HashMap::new();
    let mut cell: Vec<Option<i64>> = vec![None; n];
    let file = |k: usize, cx: &[f64], cy: &[f64], grid: &mut HashMap<i64, Vec<usize>>, cell: &mut [Option<i64>]| {
        let (gx, gy) = at(cx[k], cy[k]);
        let c = key(gx, gy);
        if cell[k] != Some(c) {
            if let Some(old) = cell[k] {
                if let Some(v) = grid.get_mut(&old) {
                    v.retain(|&j| j != k);
                }
            }
            grid.entry(c).or_default().push(k);
            cell[k] = Some(c);
        }
    };
    for k in 0..n {
        file(k, cx, cy, &mut grid, &mut cell);
    }
    let mut again = true;
    let mut pass = 0;
    let mut near: Vec<usize> = Vec::new();
    while again && pass < 200 {
        again = false;
        pass += 1;
        for i in 0..n {
            // LO: the smallest index to test. When box I goes to another
            // cell, the boxes near its new place after J are tested.
            let mut lo = i + 1;
            let mut more = true;
            while more {
                more = false;
                let c = cell[i];
                let (gx, gy) = at(cx[i], cy[i]);
                near.clear();
                for ox in -1..=1 {
                    for oy in -1..=1 {
                        if let Some(v) = grid.get(&key(gx + ox, gy + oy)) {
                            near.extend(v.iter().filter(|&&j| j >= lo));
                        }
                    }
                }
                near.sort_unstable();
                for &j in &near {
                    let dx = cx[j] - cx[i];
                    let dy = cy[j] - cy[i];
                    let ox = hw[i] + hw[j] + gap - dx.abs();
                    let oy = hh[i] + hh[j] + gap - dy.abs();
                    if ox > 0.0 && oy > 0.0 && (free[i] || free[j]) {
                        again = true;
                        // Move along the axis with the smaller overlap.
                        let fi = if free[i] { if free[j] { 0.5 } else { 1.0 } } else { 0.0 };
                        let fj = 1.0 - fi;
                        if ox < oy {
                            let d = if dx < 0.0 { -1.0 } else { 1.0 } * (ox + 0.5);
                            cx[i] -= fi * d;
                            cx[j] += fj * d;
                        } else {
                            let d = if dy < 0.0 { -1.0 } else { 1.0 } * (oy + 0.5);
                            cy[i] -= fi * d;
                            cy[j] += fj * d;
                        }
                        file(i, cx, cy, &mut grid, &mut cell);
                        file(j, cx, cy, &mut grid, &mut cell);
                        if c != cell[i] {
                            lo = j + 1;
                            more = true;
                            break;
                        }
                    }
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// N nodes of 200 x 80 in a grid, a chain and links from I to I + 40.
    pub fn graph(n: usize) -> Layout {
        let boxes: Vec<[f64; 4]> = (0..n).map(|i| [220.0 * (i % 15) as f64, 100.0 * (i / 15) as f64, 200.0, 80.0]).collect();
        let mut links: Vec<(usize, usize)> = (1..n).map(|i| (i - 1, i)).collect();
        links.extend((0..n.saturating_sub(40)).step_by(2).map(|i| (i, i + 40)));
        let ids = (0..n).map(|i| format!("n{i}")).collect();
        Layout::new(ids, &boxes, vec![true; n], &links, 40.0, 110)
    }

    /// The push on each node of all pairs, as the Elisp pair loop.
    fn exact(l: &Layout, c: i64) -> Vec<(i64, i64)> {
        let n = l.px.len();
        let mut f = vec![(0, 0); n];
        for i in 0..n {
            for j in i + 1..n {
                let (rx, ry) = push(c, l.px[i], l.py[i], l.bw[i], l.bh[i], l.px[j], l.py[j], l.bw[j], l.bh[j]);
                f[i].0 -= rx;
                f[i].1 -= ry;
                f[j].0 += rx;
                f[j].1 += ry;
            }
        }
        f
    }

    fn overlap(l: &Layout, pos: &[(f64, f64)]) -> bool {
        let n = pos.len();
        (0..n).any(|i| {
            (i + 1..n).any(|j| {
                let (ax, ay, bx, by) = (pos[i].0, pos[i].1, pos[j].0, pos[j].1);
                ax < bx + 2.0 * l.hw[j] && bx < ax + 2.0 * l.hw[i] && ay < by + 2.0 * l.hh[j] && by < ay + 2.0 * l.hh[i]
            })
        })
    }

    /// Mean center distance of the linked pairs and of all other pairs.
    fn spread(l: &Layout, pos: &[(f64, f64)]) -> (f64, f64) {
        let n = pos.len();
        let c = |i: usize| (pos[i].0 + l.hw[i], pos[i].1 + l.hh[i]);
        let d = |i: usize, j: usize| ((c(i).0 - c(j).0).powi(2) + (c(i).1 - c(j).1).powi(2)).sqrt();
        let linked: std::collections::HashSet<(usize, usize)> = l.links.iter().map(|k| (k.i.min(k.j), k.i.max(k.j))).collect();
        let (mut a, mut na, mut b, mut nb) = (0.0, 0, 0.0, 0);
        for i in 0..n {
            for j in i + 1..n {
                if linked.contains(&(i, j)) {
                    a += d(i, j);
                    na += 1;
                } else {
                    b += d(i, j);
                    nb += 1;
                }
            }
        }
        (a / na as f64, b / nb as f64)
    }

    #[test]
    fn near_pairs_are_exact_and_far_cells_are_close() {
        let mut l = graph(300);
        for _ in 0..30 {
            l.step();
        }
        for alpha in [1.0, 0.1, 0.01] {
            let c = fix(4000.0 * 4096.0 * alpha);
            l.build();
            let want = exact(&l, c);
            let mut err = 0.0;
            let mut norm = 0.0;
            for (i, w) in want.iter().enumerate() {
                let got = l.repulsion(i, c);
                err += (((got.0 - w.0) as f64).powi(2) + ((got.1 - w.1) as f64).powi(2)).sqrt();
                norm += ((w.0 as f64).powi(2) + (w.1 as f64).powi(2)).sqrt();
            }
            eprintln!("alpha {alpha}: error {}", err / norm);
            assert!(err < 0.05 * norm, "alpha {alpha}: error {err}, norm {norm}");
        }
        // Two nodes: the tree is one leaf, so the push is the exact push.
        let mut two = graph(2);
        two.build();
        let c = fix(4000.0 * 4096.0);
        let want = exact(&two, c);
        assert_eq!((two.repulsion(0, c), two.repulsion(1, c)), (want[0], want[1]));
    }

    #[test]
    fn same_spread_as_the_exact_push() {
        for n in [150, 600] {
            let (mut a, mut b) = (graph(n), graph(n));
            b.theta = 0.0;
            while a.step() && b.step() {}
            let (sa, sb) = (spread(&a, &a.separate()), spread(&b, &b.separate()));
            eprintln!("{n}: tree {sa:?}, exact {sb:?}");
            assert!((sa.0 / sb.0 - 1.0).abs() < 0.03 && (sa.1 / sb.1 - 1.0).abs() < 0.03, "{n}: {sa:?} {sb:?}");
        }
    }

    #[test]
    fn layout_spreads_without_overlap() {
        for n in [30, 150, 600] {
            let mut l = graph(n);
            while l.step() {}
            let pos = l.separate();
            assert!(!overlap(&l, &pos), "{n} nodes overlap");
            let (linked, other) = spread(&l, &pos);
            assert!(linked < 0.6 * other, "{n} nodes: linked {linked}, other {other}");
        }
    }

    #[test]
    fn fixed_nodes_stay() {
        let boxes = [[0.0, 0.0, 100.0, 50.0], [10.0, 10.0, 100.0, 50.0], [20.0, 20.0, 100.0, 50.0]];
        let mut l = Layout::new(vec!["a".into(), "b".into(), "c".into()], &boxes, vec![false, true, true], &[(0, 1)], 40.0, 110);
        while l.step() {}
        let pos = l.separate();
        assert_eq!(pos[0], (0.0, 0.0));
        assert!(!overlap(&l, &pos));
        assert_eq!(l.step, 110);
        assert!(!l.step());
    }

    #[test]
    fn separate_moves_only_free_boxes() {
        let (mut cx, mut cy) = (vec![0.0, 0.0, 5.0, 10.0], vec![0.0, 0.0, 5.0, 10.0]);
        separate(&mut cx, &mut cy, &[50.0; 4], &[20.0; 4], &[false, true, true, true], 10.0);
        assert_eq!((cx[0], cy[0]), (0.0, 0.0));
        for i in 0..4 {
            for j in i + 1..4 {
                assert!((cx[i] - cx[j]).abs() >= 110.0 || (cy[i] - cy[j]).abs() >= 50.0);
            }
        }
    }
}
