//! Emacs glue: Lisp functions that fill the scene and draw it into a canvas image.

pub mod render;

use std::cell::RefCell;
use std::time::Instant;

use emacs::{defun, Env, Error, Result, Value, Vector};
use render::{Node, Scene, View};

emacs::plugin_is_GPL_compatible!();

// The `emacs-32-experimental` feature makes the init fail with a Lisp error when
// the env of the running Emacs is smaller than `struct emacs_env_32`.
#[emacs::module(name = "canvas-graph-core")]
fn init(_: &Env) -> Result<()> {
    Ok(())
}

// ponytail: one global scene, key scenes by canvas id when several boards are needed
// Pango objects are not `Send`, so the scene is thread-local. Emacs calls modules on its main thread.
thread_local! {
    static SCENE: RefCell<Scene> = RefCell::new(Scene::default());
}

fn with_scene<T>(f: impl FnOnce(&mut Scene) -> Result<T>) -> Result<T> {
    SCENE.with(|s| f(&mut s.borrow_mut()))
}

/// Integer or float to f64.
fn num(v: Value<'_>) -> Result<f64> {
    v.into_rust::<f64>().or_else(|_| v.into_rust::<i64>().map(|i| i as f64))
}

fn index(scene: &Scene, i: i64) -> Result<usize> {
    usize::try_from(i)
        .ok()
        .filter(|&i| i < scene.nodes.len())
        .ok_or_else(|| Error::msg(format!("Node index {i} out of range (count {})", scene.nodes.len())))
}

/// Replace all nodes. Each element of NODES is [X Y W H TITLE BODY COLOR SELECTED].
#[defun]
fn set_nodes(nodes: Vector<'_>) -> Result<usize> {
    let mut out = Vec::with_capacity(nodes.len());
    for i in 0..nodes.len() {
        let v: Vector = nodes.get(i)?;
        out.push(Node {
            x: num(v.get(0)?)?,
            y: num(v.get(1)?)?,
            w: num(v.get(2)?)?,
            h: num(v.get(3)?)?,
            title: v.get(4)?,
            body: v.get(5)?,
            color: v.get::<i64>(6)? as u32 & 0xffffff,
            selected: v.get::<Value>(7)?.is_not_nil(),
        });
    }
    let count = out.len();
    with_scene(|s| {
        s.set_nodes(out);
        Ok(count)
    })
}

/// Replace all edges. Each element of EDGES is [FROM TO].
#[defun]
fn set_edges(edges: Vector<'_>) -> Result<usize> {
    let mut out = Vec::with_capacity(edges.len());
    for i in 0..edges.len() {
        let v: Vector = edges.get(i)?;
        let (a, b) = (v.get::<i64>(0)?, v.get::<i64>(1)?);
        // A negative index becomes out of range; the renderer ignores it.
        out.push((usize::try_from(a).unwrap_or(usize::MAX), usize::try_from(b).unwrap_or(usize::MAX)));
    }
    let count = out.len();
    with_scene(|s| {
        s.edges = out;
        Ok(count)
    })
}

/// Set the position of node INDEX to X, Y.
#[defun]
fn move_node(index: i64, x: Value<'_>, y: Value<'_>) -> Result<()> {
    let (x, y) = (num(x)?, num(y)?);
    with_scene(|s| {
        let i = self::index(s, index)?;
        s.nodes[i].x = x;
        s.nodes[i].y = y;
        Ok(())
    })
}

/// Select only node INDEX-OR-NIL. Nil clears the selection.
#[defun]
fn select(index: Option<i64>) -> Result<()> {
    with_scene(|s| {
        let sel = index.map(|i| self::index(s, i)).transpose()?;
        for (i, n) in s.nodes.iter_mut().enumerate() {
            n.selected = Some(i) == sel;
        }
        Ok(())
    })
}

/// Draw the scene into CANVAS. Return the draw time in milliseconds.
#[defun]
fn render(canvas: Value<'_>, width: i64, height: i64, view_x: Value<'_>, view_y: Value<'_>, zoom: Value<'_>) -> Result<f64> {
    if !(1..=16384).contains(&width) || !(1..=16384).contains(&height) {
        return Err(Error::msg(format!("Bad canvas size {width}x{height}")));
    }
    let view = View { x: num(view_x)?, y: num(view_y)?, zoom: num(zoom)? };
    if !(view.zoom.is_finite() && view.zoom > 0.0) {
        return Err(Error::msg(format!("Bad zoom {}", view.zoom)));
    }
    // Get the pointer each call: a resize of the canvas frees the old buffer.
    // A signal from `canvas_data` (NULL pointer) comes back as Err here.
    let (ptr, w, h) = canvas.with_canvas_data(|d| (d.buffer.as_mut_ptr(), d.width, d.height))?;
    if (w as i64, h as i64) != (width, height) {
        return Err(Error::msg(format!("Canvas is {w}x{h}, not {width}x{height}")));
    }
    let start = Instant::now();
    // SAFETY: the buffer has w * h pixels. No Lisp code runs until this call returns,
    // so Emacs does not resize or free the buffer.
    with_scene(|s| unsafe { s.render(ptr, w as i32, h as i32, view) }.map_err(Error::from))?;
    Ok(start.elapsed().as_secs_f64() * 1000.0)
}
