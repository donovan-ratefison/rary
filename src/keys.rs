//! The keys that are held down now, from the GTK key events of the Emacs process.
//!
//! Emacs gives no key release to Lisp, and the key repeat of the system repeats only the last
//! key. A game needs the physical state of the keys. The module adds GLib emission hooks on the
//! GtkWidget signals "key-press-event", "key-release-event" and "focus-out-event". An emission
//! hook runs at each emission, on all widgets, before the handlers. It does not stop the event,
//! so Emacs gets its keys as before.
//!
//! The GDK functions come from `dlsym`: the module does not link GTK. When Emacs has no GTK 3
//! (terminal, macOS, GTK 4), `start` returns false and installs nothing.

use std::collections::BTreeMap;
use std::ffi::{c_char, c_uint, c_ulong, c_void, CStr};
use std::panic::{catch_unwind, AssertUnwindSafe};
use std::sync::{Mutex, MutexGuard, OnceLock};

use pango::glib::ffi::{gboolean, gpointer, GTRUE};
use pango::glib::gobject_ffi as gobject;

/// Hardware key code to key name. The release removes by key code: a release of "a" after a
/// press of "A" (Shift released first) removes the key.
static DOWN: Mutex<BTreeMap<u16, String>> = Mutex::new(BTreeMap::new());

/// The installed hooks: (signal ID, hook ID).
static HOOKS: Mutex<Vec<(c_uint, c_ulong)>> = Mutex::new(Vec::new());

/// The GDK 3 functions that the hook calls.
struct Gdk {
    keyval: GetKeyval,
    keycode: GetKeycode,
    name: KeyvalName,
    lower: KeyvalToLower,
}

type GetKeyval = unsafe extern "C" fn(*const c_void, *mut c_uint) -> gboolean;
type GetKeycode = unsafe extern "C" fn(*const c_void, *mut u16) -> gboolean;
type KeyvalName = unsafe extern "C" fn(c_uint) -> *const c_char;
type KeyvalToLower = unsafe extern "C" fn(c_uint) -> c_uint;

static GDK: OnceLock<Option<Gdk>> = OnceLock::new();

/// The hook data: the kind of the signal, in the order of `SIGNALS`.
const PRESS: usize = 0;
const RELEASE: usize = 1;
const SIGNALS: [&CStr; 3] = [c"key-press-event", c"key-release-event", c"focus-out-event"];

fn lock<T>(m: &Mutex<T>) -> MutexGuard<'_, T> {
    m.lock().unwrap_or_else(|e| e.into_inner())
}

fn press(code: u16, name: String) {
    lock(&DOWN).insert(code, name);
}

fn release(code: u16) {
    lock(&DOWN).remove(&code);
}

fn clear() {
    lock(&DOWN).clear();
}

/// The names of the keys held down, each name one time.
pub fn down() -> Vec<String> {
    let mut v: Vec<String> = lock(&DOWN).values().cloned().collect();
    v.sort();
    v.dedup();
    v
}

/// The GDK functions of the process, or None when GDK 3 is not loaded.
fn gdk() -> Option<&'static Gdk> {
    GDK.get_or_init(|| {
        let sym = |name: &CStr| {
            // SAFETY: dlsym with RTLD_DEFAULT only looks up a name in the loaded libraries.
            let p = unsafe { libc::dlsym(libc::RTLD_DEFAULT, name.as_ptr()) };
            (!p.is_null()).then_some(p)
        };
        let (keyval, keycode) = (sym(c"gdk_event_get_keyval")?, sym(c"gdk_event_get_keycode")?);
        let (name, lower) = (sym(c"gdk_keyval_name")?, sym(c"gdk_keyval_to_lower")?);
        // SAFETY: the types are the C prototypes of GDK 3.
        unsafe {
            Some(Gdk {
                keyval: std::mem::transmute::<*mut c_void, GetKeyval>(keyval),
                keycode: std::mem::transmute::<*mut c_void, GetKeycode>(keycode),
                name: std::mem::transmute::<*mut c_void, KeyvalName>(name),
                lower: std::mem::transmute::<*mut c_void, KeyvalToLower>(lower),
            })
        }
    })
    .as_ref()
}

/// The emission hook. It only writes the table, and returns TRUE to keep the hook.
unsafe extern "C" fn hook(
    _: *mut gobject::GSignalInvocationHint,
    n: c_uint,
    values: *const gobject::GValue,
    data: gpointer,
) -> gboolean {
    let _ = catch_unwind(AssertUnwindSafe(|| {
        let kind = data as usize;
        if kind != PRESS && kind != RELEASE {
            clear();
            return;
        }
        let Some(g) = gdk() else { return };
        if n < 2 {
            return;
        }
        // SAFETY: the values are the instance and the GdkEvent of a GtkWidget event signal.
        unsafe {
            let event = gobject::g_value_get_boxed(values.add(1));
            let (mut code, mut val) = (0u16, 0);
            if event.is_null() || (g.keycode)(event, &mut code) == 0 {
                return;
            }
            if kind == RELEASE {
                release(code);
            } else if (g.keyval)(event, &mut val) != 0 {
                // ponytail: the name is the lower case keyval with the modifiers of the press
                // ("exclam" for Shift+1), use the keymap level 0 if a game needs the plain key.
                let name = (g.name)((g.lower)(val));
                if !name.is_null() {
                    press(code, CStr::from_ptr(name).to_string_lossy().into_owned());
                }
            }
        }
    }));
    GTRUE
}

/// Install the hooks. Return true when they are installed, false when GTK 3 is not there.
pub fn start() -> bool {
    let mut hooks = lock(&HOOKS);
    if !hooks.is_empty() {
        return true;
    }
    if gdk().is_none() {
        return false;
    }
    // SAFETY: plain GObject calls. A type with no class yet has no widget and no signal.
    unsafe {
        let widget = gobject::g_type_from_name(c"GtkWidget".as_ptr());
        if widget == 0 || gobject::g_type_class_peek(widget).is_null() {
            return false;
        }
        let ids = SIGNALS.map(|s| gobject::g_signal_lookup(s.as_ptr(), widget));
        if ids.contains(&0) {
            return false;
        }
        for (kind, id) in ids.into_iter().enumerate() {
            let h = gobject::g_signal_add_emission_hook(id, 0, Some(hook), kind as gpointer, None);
            hooks.push((id, h));
        }
    }
    clear();
    true
}

/// Remove the hooks and empty the table.
pub fn stop() {
    for (id, h) in lock(&HOOKS).drain(..) {
        // SAFETY: the hook IDs come from `start`.
        unsafe { gobject::g_signal_remove_emission_hook(id, h) };
    }
    clear();
}

#[cfg(test)]
mod tests {
    use super::*;

    // One test: the table is global.
    #[test]
    fn table_and_no_gtk() {
        stop();
        press(114, "Right".into());
        press(65, "space".into());
        assert_eq!(down(), ["Right", "space"]);
        release(65);
        release(999);
        assert_eq!(down(), ["Right"]);
        press(40, "a".into());
        press(41, "a".into());
        assert_eq!(down(), ["Right", "a"]);
        clear();
        assert!(down().is_empty());
        // No GTK in cargo test: no hook, no crash.
        assert!(!start());
        stop();
        assert!(down().is_empty());
    }
}
