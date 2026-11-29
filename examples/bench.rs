//! Renderer benchmark without Emacs: `make bench-render`.
//! The demo scene follows the same rules as `rary-demo` in rary.el.

use std::time::Instant;

use rary_core::render::{Backdrop, Decor, Edge, EdgeKind, Fill, HudItem, Node, NodeKind, Scene, Shape, View};

const WORDS: [&str; 24] = [
    "graph", "node", "edge", "canvas", "emacs", "module", "pixel", "frame", "render", "layout",
    "text", "card", "board", "zoom", "pan", "drag", "scene", "buffer", "cairo", "pango", "list",
    "vector", "window", "point",
];
const COLORS: [u32; 6] = [0xdbeafe, 0xdcfce7, 0xfef3c7, 0xfce7f3, 0xede9fe, 0xffedd5];
const W: i32 = 1920;
const H: i32 = 1080;
const FRAMES: usize = 200;
// Middle of the grid: nodes cover x 0..6460, y 0..2960.
const CX: f64 = 3230.0;
const CY: f64 = 1480.0;

fn demo_scene() -> Scene {
    let nodes = (0..500)
        .map(|n| Node {
            id: format!("n{n}"),
            x: (n % 25) as f64 * 260.0,
            y: (n / 25) as f64 * 150.0,
            w: 220.0,
            h: 110.0,
            title: format!("Card {n}"),
            markup: (0..15 + (n * 7) % 26).map(|i| WORDS[(n * 13 + i * 7) % WORDS.len()]).collect::<Vec<_>>().join(" "),
            kind: NodeKind::Card,
            color: Some(COLORS[n % 6]),
        })
        .collect();
    let edge = |(a, b): (usize, usize)| Edge {
        id: format!("e{a}-{b}"),
        from: format!("n{a}"),
        to: format!("n{b}"),
        label: String::new(),
        kind: EdgeKind::Arrow,
    };
    let mut scene = Scene::default();
    scene.set_nodes(nodes).expect("unique IDs");
    scene.set_edges((0..499).map(|n| (n, n + 1)).chain((0..475).step_by(3).map(|n| (n, n + 25))).map(edge).collect());
    scene
}

/// 40 tinted SVG sprites with labels on two ground lines, a backdrop and a HUD.
fn sprite_scene() -> Scene {
    let assets = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/assets");
    let files = ["person.svg", "tree.svg", "phone.svg"].map(|f| assets.join(f));
    let mut scene = Scene::default();
    let nodes = (0..40)
        .map(|n| {
            let (w, h) = [(60.0, 130.0), (120.0, 200.0), (70.0, 150.0)][n % 3];
            Node {
                id: format!("s{n}"),
                x: (n % 20) as f64 * 100.0,
                y: if n < 20 { 450.0 } else { 900.0 } - h,
                w,
                h,
                title: format!("{} {n}", WORDS[n % WORDS.len()]),
                markup: String::new(),
                kind: NodeKind::Image,
                color: None,
            }
        })
        .collect();
    scene.set_nodes(nodes).expect("unique IDs");
    for n in 0..40 {
        let ok = scene.set_node_image(&format!("s{n}"), Some(&files[n % 3]), Some(COLORS[n % 6] & 0x7f7f7f), n % 2 == 1);
        assert_eq!(ok, Some(true));
    }
    let band = |rect, top, bottom| Backdrop { rect, top, bottom };
    scene.backdrop = vec![
        band([-1e6, -1e6, 1e6, 450.0], 0x93c5fd, 0xe0f2fe),
        band([-1e6, 450.0, 1e6, 1e6], 0x86b46b, 0x4d7c3a),
        band([1000.0, 0.0, 2000.0, 450.0], 0xa5b4fc, 0xede9fe),
    ];
    scene.hud = vec![HudItem { text: "Mardi 8 octobre".into(), fx: 0.5, py: 16.0, align: 0.5, size: 18.0, color: None }];
    scene
}

/// The sprite scene with a decor: 4 hills of 80 points (two with parallax), 60 trees
/// (a rectangle and an ellipse), 12 clouds (3 ellipses), a radial shadow below each sprite,
/// and the past in gray.
fn decor_scene() -> Scene {
    let mut scene = sprite_scene();
    let item = |shape, fill, parallax| Decor { front: false, shape, fill, parallax, saturation: false };
    let solid = |shape, c: u32, a: f64| item(shape, Fill::Solid((c, a)), 1.0);
    let mut d = Vec::new();
    for (k, (base, parallax)) in [(380.0, 0.5), (420.0, 0.75), (830.0, 0.75), (870.0, 1.0)].into_iter().enumerate() {
        let mut p: Vec<f64> = (0..78)
            .flat_map(|i| {
                let x = -1000.0 + 4000.0 * i as f64 / 77.0;
                [x, base - 40.0 * (0.6 * (x / 260.0 + k as f64).sin() + 0.4 * (x / 113.0).sin())]
            })
            .collect();
        p.extend([3000.0, base + 200.0, -1000.0, base + 200.0]);
        d.push(item(Shape::Path(p), Fill::Solid((0x8cc084, 0.55)), parallax));
    }
    for n in 0..60 {
        let (x, y) = ((n % 30) as f64 * 70.0 + 20.0, if n < 30 { 440.0 } else { 890.0 });
        d.push(solid(Shape::Rect([x - 2.0, y - 14.0, x + 2.0, y, 1.5]), 0xb07a55, 1.0));
        d.push(solid(Shape::Ellipse([x, y - 22.0, 11.0, 14.0]), 0x4e8b66, 1.0));
    }
    for n in 0..12 {
        let (x, y) = ((n % 6) as f64 * 330.0, if n < 6 { 120.0 } else { 600.0 });
        for (dx, dy, r) in [(-22.0, 0.0, 16.0), (6.0, -10.0, 22.0), (32.0, 2.0, 14.0)] {
            d.push(solid(Shape::Ellipse([x + dx, y + dy, r, r]), 0xfff7ea, 0.8));
        }
    }
    for n in scene.nodes() {
        let (cx, cy, r) = (n.x + n.w / 2.0, n.y + n.h, n.w * 0.6);
        d.push(item(Shape::Ellipse([cx, cy, r, 6.0]), Fill::Radial([cx, cy, r], (0x3a3852, 0.35), (0x3a3852, 0.0)), 1.0));
    }
    d.push(Decor { front: true, saturation: true, ..solid(Shape::Rect([-1e6, -1e6, 900.0, 1e6, 0.0]), 0x808080, 0.45) });
    scene.decor = d;
    scene
}

/// Zoom at frame I of N: smooth ramp 0.15 to 2.0 and back (same formula in rary.el).
fn ramp(i: usize, n: usize) -> f64 {
    let s = 2.0 * i as f64 / (n - 1) as f64;
    let u = if s <= 1.0 { s } else { 2.0 - s };
    let smooth = (1.0 - (std::f64::consts::PI * u).cos()) / 2.0;
    0.15 * (2.0f64 / 0.15).powf(smooth)
}

fn centered(zoom: f64) -> View {
    View { x: CX - W as f64 / 2.0 / zoom, y: CY - H as f64 / 2.0 / zoom, zoom }
}

fn stats(ms: &mut [f64]) -> (f64, f64) {
    ms.sort_by(f64::total_cmp);
    (ms[ms.len() / 2], ms[(ms.len() * 95).div_ceil(100) - 1])
}

fn main() {
    let mut scene = demo_scene();
    let mut px = vec![0u32; (W * H) as usize];
    let mut frame = |scene: &mut Scene, view: View| {
        let t = Instant::now();
        unsafe { scene.render(px.as_mut_ptr(), W, H, view) }.expect("render");
        t.elapsed().as_secs_f64() * 1000.0
    };
    let origin = View { x: 0.0, y: 0.0, zoom: 1.0 };
    let cases = [
        ("a static zoom 1.0", (|_| View { x: 0.0, y: 0.0, zoom: 1.0 }) as fn(usize) -> View),
        ("b pan zoom 1.0", |i| View { x: 8.0 * i as f64, y: 0.0, zoom: 1.0 }),
        ("c zoom ramp 0.15-2.0", |i| centered(ramp(i, FRAMES))),
        ("d static zoom 0.15", |_| centered(0.15)),
        ("e static zoom 0.5", |_| centered(0.5)),
    ];
    println!("{W}x{H}, {FRAMES} frames per case, times in ms");
    println!("{:<22} {:>8} {:>8} {:>6}", "case", "median", "p95", "drawn");
    // Cases f to h again with the minimap on, then with flow edges and a clock at 60 frames per second.
    let extra = [
        ("f pan + minimap", cases[1].1, true, false),
        ("g zoom + minimap", cases[2].1, true, false),
        ("h pan + flow edges", cases[1].1, false, true),
        ("i zoom + flow edges", cases[2].1, false, true),
    ];
    let all = cases.iter().map(|&(n, v)| (n, v, false, false)).chain(extra);
    for (name, view, minimap, flow) in all {
        scene.set_minimap(minimap);
        if flow {
            let edges = scene.edges.iter().map(|e| Edge { kind: EdgeKind::Flow, ..e.clone() }).collect();
            scene.set_edges(edges);
        }
        frame(&mut scene, view(0)); // warm-up
        let mut ms: Vec<f64> = (0..FRAMES)
            .map(|i| {
                scene.time = i as f64 / 60.0;
                frame(&mut scene, view(i))
            })
            .collect();
        let halves = (stats(&mut ms[..FRAMES / 2].to_vec()).0, stats(&mut ms[FRAMES / 2..].to_vec()).0);
        let (med, p95) = stats(&mut ms);
        print!("{name:<22} {med:>8.2} {p95:>8.2} {:>6}", scene.drawn);
        if name.starts_with('c') || name.starts_with('g') || name.starts_with('i') {
            print!("   median zoom in {:.2}, zoom out {:.2}", halves.0, halves.1);
        }
        println!();
    }

    // Image nodes: the view moves 2 pixels at each frame, the sprites come from the raster cache.
    let mut sprites = sprite_scene();
    let pan = |i: usize| View { x: -100.0 + 2.0 * i as f64, y: 0.0, zoom: 1.0 };
    frame(&mut sprites, pan(0)); // warm-up
    let (med, p95) = stats(&mut (0..FRAMES).map(|i| frame(&mut sprites, pan(i))).collect::<Vec<_>>());
    println!("{:<22} {med:>8.2} {p95:>8.2} {:>6}", "j sprites", sprites.drawn);
    // The same pan with the decor.
    let mut decor = decor_scene();
    frame(&mut decor, pan(0)); // warm-up
    let (med, p95) = stats(&mut (0..FRAMES).map(|i| frame(&mut decor, pan(i))).collect::<Vec<_>>());
    println!("{:<22} {med:>8.2} {p95:>8.2} {:>6}", "k decor", decor.drawn);

    scene.set_minimap(false);
    std::fs::create_dir_all("out").expect("out dir");
    for (zoom, view) in [(1.0, origin), (0.5, centered(0.5)), (0.15, centered(0.15))] {
        // The PNG writer needs a surface that Cairo owns: draw into its buffer (stride is W * 4).
        let mut img = cairo::ImageSurface::create(cairo::Format::ARgb32, W, H).expect("surface");
        {
            let mut data = img.data().expect("surface data");
            unsafe { scene.render(data.as_mut_ptr().cast(), W, H, view) }.expect("render");
        }
        let path = format!("out/zoom-{zoom}.png");
        img.write_to_png(&mut std::fs::File::create(&path).expect("png file")).expect("png");
        println!("wrote {path}");
    }
}
