//! Raster files other than PNG (JPEG, GIF, and the formats of the loaders of the system, for
//! example WebP) through gdk-pixbuf. The module does not link gdk-pixbuf: it comes from `dlopen`,
//! as the GDK functions of keys.rs. A GTK Emacs has it loaded already. Without it, `load` returns
//! None and the image shows its placeholder.

use std::ffi::{c_char, c_int, c_void, CStr, CString};
use std::os::unix::ffi::OsStrExt;
use std::path::Path;
use std::sync::OnceLock;

use cairo::{Format, ImageSurface};
use pango::glib::ffi as glib;
use pango::glib::gobject_ffi as gobject;

type NewFromFile = unsafe extern "C" fn(*const c_char, *mut *mut glib::GError) -> *mut c_void;
type GetInt = unsafe extern "C" fn(*const c_void) -> c_int;
type GetPixels = unsafe extern "C" fn(*const c_void) -> *const u8;

/// The gdk-pixbuf functions that `load` calls.
struct Api {
    new_from_file: NewFromFile,
    width: GetInt,
    height: GetInt,
    rowstride: GetInt,
    channels: GetInt,
    alpha: GetInt,
    pixels: GetPixels,
}

static API: OnceLock<Option<Api>> = OnceLock::new();

fn api() -> Option<&'static Api> {
    API.get_or_init(|| {
        // SAFETY: dlopen of a system library by its soname; the handle stays open.
        let lib = unsafe { libc::dlopen(c"libgdk_pixbuf-2.0.so.0".as_ptr(), libc::RTLD_NOW | libc::RTLD_LOCAL) };
        if lib.is_null() {
            return None;
        }
        let sym = |name: &CStr| {
            // SAFETY: dlsym looks up a name in the library of LIB.
            let p = unsafe { libc::dlsym(lib, name.as_ptr()) };
            (!p.is_null()).then_some(p)
        };
        // SAFETY: the types are the C prototypes of gdk-pixbuf 2.
        unsafe {
            Some(Api {
                new_from_file: std::mem::transmute::<*mut c_void, NewFromFile>(sym(c"gdk_pixbuf_new_from_file")?),
                width: std::mem::transmute::<*mut c_void, GetInt>(sym(c"gdk_pixbuf_get_width")?),
                height: std::mem::transmute::<*mut c_void, GetInt>(sym(c"gdk_pixbuf_get_height")?),
                rowstride: std::mem::transmute::<*mut c_void, GetInt>(sym(c"gdk_pixbuf_get_rowstride")?),
                channels: std::mem::transmute::<*mut c_void, GetInt>(sym(c"gdk_pixbuf_get_n_channels")?),
                alpha: std::mem::transmute::<*mut c_void, GetInt>(sym(c"gdk_pixbuf_get_has_alpha")?),
                pixels: std::mem::transmute::<*mut c_void, GetPixels>(sym(c"gdk_pixbuf_read_pixels")?),
            })
        }
    })
    .as_ref()
}

/// The image of the raster file at PATH as a Cairo surface, or None. An animation (GIF) gives
/// its first frame.
pub fn load(path: &Path) -> Option<ImageSurface> {
    let api = api()?;
    let name = CString::new(path.as_os_str().as_bytes()).ok()?;
    let mut err: *mut glib::GError = std::ptr::null_mut();
    // SAFETY: NAME is a C string; ERR gets a GError on failure, freed below.
    let pb = unsafe { (api.new_from_file)(name.as_ptr(), &mut err) };
    if !err.is_null() {
        // SAFETY: a GError of the call.
        unsafe { glib::g_error_free(err) };
    }
    if pb.is_null() {
        return None;
    }
    // SAFETY: PB is a live GdkPixbuf until the unref.
    let out = unsafe { surface(api, pb) };
    // SAFETY: the reference of gdk_pixbuf_new_from_file.
    unsafe { gobject::g_object_unref(pb as *mut gobject::GObject) };
    out
}

/// Copy the 8-bit RGB or RGBA pixels of PB to a new ARGB32 surface (premultiplied alpha).
unsafe fn surface(api: &Api, pb: *const c_void) -> Option<ImageSurface> {
    let (w, h) = ((api.width)(pb), (api.height)(pb));
    let (stride, n, alpha) = ((api.rowstride)(pb) as usize, (api.channels)(pb) as usize, (api.alpha)(pb) != 0);
    if w <= 0 || h <= 0 || n < if alpha { 4 } else { 3 } {
        return None;
    }
    let (w, h) = (w as usize, h as usize);
    // The last row has only W * N bytes, not a full stride.
    let src = std::slice::from_raw_parts((api.pixels)(pb), stride * (h - 1) + w * n);
    let mut s = ImageSurface::create(Format::ARgb32, w as i32, h as i32).ok()?;
    let ds = s.stride() as usize;
    {
        let mut data = s.data().ok()?;
        for y in 0..h {
            for x in 0..w {
                let p = &src[y * stride + x * n..];
                let a = if alpha { p[3] as u32 } else { 255 };
                let pre = |c: u8| (c as u32 * a + 127) / 255;
                let v = (a << 24) | (pre(p[0]) << 16) | (pre(p[1]) << 8) | pre(p[2]);
                data[y * ds + x * 4..y * ds + x * 4 + 4].copy_from_slice(&v.to_ne_bytes());
            }
        }
    }
    s.mark_dirty();
    Some(s)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pixel(s: &mut ImageSurface, x: usize) -> u32 {
        let data = s.data().unwrap();
        u32::from_ne_bytes(data[x * 4..x * 4 + 4].try_into().unwrap())
    }

    #[test]
    fn jpeg_gif_first_frame_and_bad_files() {
        if api().is_none() {
            eprintln!("no gdk-pixbuf: skipped");
            return;
        }
        let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("test/images");
        let mut jpg = load(&dir.join("green.jpg")).expect("the JPEG loads");
        assert_eq!((jpg.width(), jpg.height()), (4, 2));
        let p = pixel(&mut jpg, 0);
        assert_eq!(p >> 24, 255);
        assert!((p >> 8 & 255) > 240 && (p >> 16 & 255) < 16, "green: {p:08x}");
        // Frame 1 is red and frame 2 blue: the first frame shows.
        let mut gif = load(&dir.join("two-frames.gif")).expect("the GIF loads");
        assert_eq!((gif.width(), gif.height()), (2, 1));
        assert_eq!(pixel(&mut gif, 0), 0xffff0000);
        assert!(load(&dir.join("missing.jpg")).is_none());
        let bad = std::env::temp_dir().join(format!("rary-pixbuf-{}.jpg", std::process::id()));
        std::fs::write(&bad, b"not an image").unwrap();
        assert!(load(&bad).is_none());
        std::fs::remove_file(&bad).unwrap();
    }
}
