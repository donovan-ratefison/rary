//! Colors that follow the theme: the card colors in a dark theme, the edge colors and the
//! background dots.

use crate::render::{contrast, luminance};

/// A theme is dark when its background has a relative luminance under this value.
pub const DARK: f64 = 0.2;

/// Lightness (HSL, 0 to 1) of a card color in a dark theme, above the lightness of the
/// theme node fill.
const DARK_CARD_L: f64 = 0.13;
/// Saturation factor of a card color in a dark theme.
const DARK_CARD_S: f64 = 0.42;

/// Contrast range (WCAG ratio) of an edge color with the background. The node colors are
/// light fills, so an edge in such a color needs a darker tone on a light board. On a dark
/// board, a light fill is too bright for a line, so the range has a top there.
const EDGE_MIN: f64 = 3.0;
const EDGE_MAX_DARK: f64 = 6.5;
/// Largest HSL saturation of an edge tone: a calm line, not a neon one.
const EDGE_S: f64 = 0.7;

/// Lightness difference (CIE L*, 0 to 100) between the background and the dots.
const DOT_LIGHT: f64 = 20.0;
const DOT_DARK: f64 = 12.0;

/// True when the theme with the background color BG is dark.
pub fn dark(bg: u32) -> bool {
    luminance(bg) < DARK
}

/// The color that a card of color C shows in a dark theme with the node fill FILL: the same
/// hue, a lower saturation, and a lightness a bit above FILL. A color that is already
/// darker stays. The stored color does not change: only the draw uses this color.
pub fn dark_card(c: u32, fill: u32) -> u32 {
    let (h, s, l) = hsl(c);
    let target = (hsl(fill).2 + DARK_CARD_L).min(0.45);
    if l <= target { c } else { from_hsl(h, s * DARK_CARD_S, target) }
}

/// The color that an edge of color C shows on the background BG: C when its contrast with
/// BG is in the range of the edges, else the same hue (with at most EDGE_S of saturation)
/// at the HSL lightness that gives the nearest end of the range. The tone is darker than BG
/// on a light board and lighter on a dark board.
pub fn edge(c: u32, bg: u32) -> u32 {
    let k = contrast(c, bg);
    let dark = dark(bg);
    let away = (luminance(c) > luminance(bg)) == dark;
    let want = match (away, k) {
        (true, k) if k < EDGE_MIN => EDGE_MIN,
        (true, k) if dark && k > EDGE_MAX_DARK => EDGE_MAX_DARK,
        (true, _) => return c,
        // A color on the other side of the background (a light line on a light board).
        (false, _) => EDGE_MIN,
    };
    let (h, s, _) = hsl(c);
    let s = s.min(EDGE_S);
    // Bisection on the lightness from the background side to black or white: the contrast
    // grows monotonically on that way.
    let (mut lo, mut hi) = if dark { (hsl(bg).2, 1.0) } else { (0.0, hsl(bg).2) };
    for _ in 0..24 {
        let l = (lo + hi) / 2.0;
        let more = contrast(from_hsl(h, s, l), bg) > want;
        if more == dark { hi = l } else { lo = l }
    }
    from_hsl(h, s, (lo + hi) / 2.0)
}

/// The color of the background dots: the background BG moved to the foreground FG until the
/// lightness changes by a small step. The step is smaller in a dark theme, where light dots
/// on a dark background catch the eye more.
pub fn dot(bg: u32, fg: u32) -> u32 {
    let l0 = lightness(bg);
    let step = if dark(bg) { DOT_DARK } else { DOT_LIGHT };
    // Bisection on the mix factor: the lightness changes monotonically along the mix.
    let (mut lo, mut hi) = (0.0, 1.0);
    for _ in 0..20 {
        let t = (lo + hi) / 2.0;
        if (lightness(crate::render::mix(bg, fg, t)) - l0).abs() < step { lo = t } else { hi = t }
    }
    crate::render::mix(bg, fg, hi)
}

/// CIE L* lightness of a color, 0 to 100.
pub fn lightness(c: u32) -> f64 {
    let y = luminance(c);
    if y > 0.008856 { 116.0 * y.cbrt() - 16.0 } else { 903.3 * y }
}

/// Hue (0 to 6), saturation and lightness (0 to 1) of a color.
fn hsl(c: u32) -> (f64, f64, f64) {
    let f = |s: u32| ((c >> s) & 0xff) as f64 / 255.0;
    let (r, g, b) = (f(16), f(8), f(0));
    let (max, min) = (r.max(g).max(b), r.min(g).min(b));
    let (l, d) = ((max + min) / 2.0, max - min);
    if d == 0.0 {
        return (0.0, 0.0, l);
    }
    let s = d / (1.0 - (2.0 * l - 1.0).abs());
    let h = if max == r { ((g - b) / d).rem_euclid(6.0) } else if max == g { (b - r) / d + 2.0 } else { (r - g) / d + 4.0 };
    (h, s, l)
}

fn from_hsl(h: f64, s: f64, l: f64) -> u32 {
    let c = (1.0 - (2.0 * l - 1.0).abs()) * s;
    let x = c * (1.0 - (h.rem_euclid(2.0) - 1.0).abs());
    let (r, g, b) = match h as u32 {
        0 => (c, x, 0.0),
        1 => (x, c, 0.0),
        2 => (0.0, c, x),
        3 => (0.0, x, c),
        4 => (x, 0.0, c),
        _ => (c, 0.0, x),
    };
    let ch = |v: f64| (((v + l - c / 2.0) * 255.0).round().clamp(0.0, 255.0)) as u32;
    (ch(r) << 16) | (ch(g) << 8) | ch(b)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::render::{contrast, text_colors, Theme};

    /// `rary-colors` in rary.el.
    const PALETTE: [u32; 8] = [0xdbeafe, 0xdcfce7, 0xfef3c7, 0xfce7f3, 0xede9fe, 0xffedd5, 0xfee2e2, 0xe5e7eb];

    /// The theme vector of `rary-theme` for modus-vivendi.
    fn vivendi() -> Theme {
        Theme { background: 0x000000, fill: 0x0f0f0f, border: 0x7a7a7a, title: 0xffffff, text: 0xd9d9d9, edge: 0x989898, selection: 0x7b7b7b, font: "Sans 10".into() }
    }

    #[test]
    fn hsl_round_trip() {
        for c in PALETTE.iter().copied().chain([0x000000, 0xffffff, 0xff0000, 0x123456, 0x7f7f7f]) {
            let (h, s, l) = hsl(c);
            assert_eq!(from_hsl(h, s, l), c, "{c:06x}");
        }
    }

    #[test]
    fn dark_cards_keep_the_hue_and_readable_text() {
        let t = vivendi();
        assert!(dark(t.background) && !dark(0xffffff));
        for c in PALETTE {
            let d = dark_card(c, t.fill);
            let ((h0, s0, _), (h1, s1, l1)) = (hsl(c), hsl(d));
            assert!(l1 < 0.3 && s1 <= s0 + 1e-9, "{c:06x} -> {d:06x}");
            // Gray stays gray, a hue stays (within the rounding to 8 bits).
            assert!(s0 < 0.2 || (h0 - h1).abs() < 0.15, "{c:06x} -> {d:06x}");
            let (title, body) = text_colors(&t, d);
            assert!(contrast(title, d) >= 4.5 && contrast(body, d) >= 4.5, "{c:06x} -> {d:06x}");
            // The card stands out from the board a bit.
            assert!(contrast(d, t.background) > 1.1, "{c:06x} -> {d:06x}");
        }
        // A color darker than the target stays.
        assert_eq!(dark_card(0x1e293b, t.fill), 0x1e293b);
    }

    #[test]
    fn edge_tones_keep_the_hue_and_have_contrast() {
        // The light and dark looks of rary.el (`rary--light-theme`, `rary--dark-theme`), the
        // default theme and modus-vivendi.
        for bg in [0xf5f6f8, 0x1b1c20, 0xf6f7f9, 0x000000] {
            for c in PALETTE.iter().copied().chain([0xef4444, 0x2563eb, 0x111827, 0xffffff]) {
                let e = edge(c, bg);
                let k = contrast(e, bg);
                assert!(k >= EDGE_MIN - 0.05, "{c:06x} on {bg:06x}: {e:06x} {k}");
                if dark(bg) {
                    assert!(k <= EDGE_MAX_DARK + 0.15 && luminance(e) > luminance(bg), "{c:06x} on {bg:06x}: {e:06x} {k}");
                }
                let ((h0, s0, _), (h1, _, _)) = (hsl(c), hsl(e));
                assert!(s0 < 0.2 || (h0 - h1).abs() < 0.15, "{c:06x} -> {e:06x}");
            }
        }
        // A color in the range stays.
        assert_eq!(edge(0x2563eb, 0xffffff), 0x2563eb);
        assert_eq!(edge(0x111827, 0xf5f6f8), 0x111827);
        // A light fill gets a darker tone on a light board, a less bright one on a dark board.
        assert!(lightness(edge(0xdbeafe, 0xf5f6f8)) < 70.0);
        assert!(lightness(edge(0xdbeafe, 0x1b1c20)) < lightness(0xdbeafe));
    }

    #[test]
    fn dots_are_a_small_step_from_the_background() {
        for (bg, fg) in [(0xffffff, 0x000000), (0x000000, 0xffffff), (0xf6f7f9, 0x1f2937), (0x282c34, 0xbbc2cf)] {
            let d = dot(bg, fg);
            let step = (lightness(d) - lightness(bg)).abs();
            let want = if dark(bg) { DOT_DARK } else { DOT_LIGHT };
            assert!((step - want).abs() < 0.5, "{bg:06x}: {d:06x} step {step}");
        }
    }
}
