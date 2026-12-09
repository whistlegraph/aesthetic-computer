// draw.rs — the pictures NCCd draws itself: the donut, the wordmark, the QR code.
//
// The Mac app's donut is a SceneKit model. Here it is the flat mark of
// Donut.swift (a ring of dough, a ring of icing with a wavy edge) drawn with
// Cairo, with sprinkles that turn slowly and a band of light now and then.

use gtk::{cairo, gdk, glib};
use std::f64::consts::PI;

use crate::theme::{Colors, Rgb, PALETTE};

fn set(cr: &cairo::Context, c: Rgb, alpha: f64) {
    cr.set_source_rgba(c.0, c.1, c.2, alpha);
}

fn ring(cr: &cairo::Context, cx: f64, cy: f64, outer: impl Fn(f64) -> f64, inner: impl Fn(f64) -> f64) {
    cr.new_path();
    for radius in [&outer as &dyn Fn(f64) -> f64, &inner] {
        for step in 0..=160 {
            let a = step as f64 / 160.0 * 2.0 * PI;
            let (x, y) = (cx + radius(a) * a.cos(), cy + radius(a) * a.sin());
            if step == 0 {
                cr.move_to(x, y)
            } else {
                cr.line_to(x, y)
            }
        }
        cr.close_path();
    }
    cr.set_fill_rule(cairo::FillRule::EvenOdd);
}

pub const HOLE: f64 = 0.40; // the hole's radius, as a share of the donut's

// The donut at (cx, cy), radius r, at time t (seconds).
pub fn donut(cr: &cairo::Context, c: &Colors, cx: f64, cy: f64, r: f64, t: f64) {
    // its shadow
    cr.save().ok();
    cr.translate(r * 0.05, r * 0.09);
    ring(cr, cx, cy, |_| r, |_| r * HOLE);
    cr.set_source_rgba(0.0, 0.0, 0.0, 0.22);
    let _ = cr.fill();
    cr.restore().ok();

    ring(cr, cx, cy, |_| r, |_| r * HOLE);
    set(cr, c.dough, 1.0);
    let _ = cr.fill();
    // the dough's rim, a little darker inside
    ring(cr, cx, cy, |_| r * HOLE + r * 0.05, |_| r * HOLE);
    set(cr, c.dough.blend(0.25, Rgb(0.35, 0.2, 0.05)), 1.0);
    let _ = cr.fill();

    ring(cr, cx, cy, |a| r * (0.905 + 0.035 * (11.0 * a).sin()), |a| r * (HOLE + 0.095 + 0.022 * (7.0 * a + 1.0).sin()));
    set(cr, c.icing, 1.0);
    let _ = cr.fill_preserve();
    // a band of light that crosses the icing every few seconds
    let phase = (t % 7.0) / 7.0;
    let shine = cairo::LinearGradient::new(cx - r, cy - r, cx + r, cy + r);
    let at = phase * 1.6 - 0.3;
    shine.add_color_stop_rgba((at - 0.12).clamp(0.0, 1.0), 1.0, 1.0, 1.0, 0.0);
    shine.add_color_stop_rgba(at.clamp(0.0, 1.0), 1.0, 1.0, 1.0, 0.35);
    shine.add_color_stop_rgba((at + 0.12).clamp(0.0, 1.0), 1.0, 1.0, 1.0, 0.0);
    let _ = cr.set_source(&shine);
    let _ = cr.fill();

    // sprinkles, in the club's colours, turning slowly
    let turn = t * 0.12;
    for i in 0..46 {
        let k = i as f64;
        let a = k * 2.399963 + turn; // the golden angle spreads them evenly
        let band = 0.56 + 0.30 * ((k * 0.618).fract());
        let (x, y) = (cx + r * band * a.cos(), cy + r * band * a.sin());
        cr.save().ok();
        cr.translate(x, y);
        cr.rotate(a * 3.0 + k);
        let w = r * 0.075;
        let h = r * 0.024;
        rounded(cr, -w / 2.0, -h / 2.0, w, h, h / 2.0);
        set(cr, Rgb::hex(PALETTE[i % PALETTE.len()]).unwrap_or(c.icing), 1.0);
        if i % 7 == 3 {
            cr.set_source_rgb(1.0, 1.0, 1.0);
        }
        let _ = cr.fill();
        cr.restore().ok();
    }
}

pub fn rounded(cr: &cairo::Context, x: f64, y: f64, w: f64, h: f64, r: f64) {
    let r = r.min(w / 2.0).min(h / 2.0);
    cr.new_sub_path();
    cr.arc(x + w - r, y + r, r, -PI / 2.0, 0.0);
    cr.arc(x + w - r, y + h - r, r, 0.0, PI / 2.0);
    cr.arc(x + r, y + h - r, r, PI / 2.0, PI);
    cr.arc(x + r, y + r, r, PI, 1.5 * PI);
    cr.close_path();
}

// The wordmark "NCCd", in chunky pixels (Sources/UI.swift, NCCLogo): the club's
// NCC and a small d for donut, each letter standing on a darker copy of itself.
const LETTERS: [(&[&str], bool); 4] = [
    (&["XX..XX", "XXX.XX", "XXXXXX", "XXXXXX", "XX.XXX", "XX..XX", "XX..XX"], false),
    (&[".XXXX", "XXXXX", "XX...", "XX...", "XX...", "XXXXX", ".XXXX"], false),
    (&[".XXXX", "XXXXX", "XX...", "XX...", "XX...", "XXXXX", ".XXXX"], false),
    (&["...XX", "...XX", ".XXXX", "XXXXX", "XX.XX", "XXXXX", ".XXXX"], true),
];
pub const WORD_COLUMNS: f64 = 24.0;
pub const WORD_ROWS: f64 = 7.0;

pub fn wordmark(cr: &cairo::Context, c: &Colors, x0: f64, y0: f64, cell: f64, t: f64) {
    let mut x = x0;
    for (rows, d) in LETTERS {
        let color = if d { c.icing } else { c.word };
        // the d rocks a little now and then
        let lift = if d && (t % 6.0) < 0.5 { -cell * ((t % 6.0) / 0.5 * PI).sin() } else { 0.0 };
        for pass in 0..2 {
            let (dx, dy, col) = if pass == 0 { (cell * 0.5, cell * 0.5, color.blend(0.55, Rgb(0.0, 0.0, 0.0))) } else { (0.0, 0.0, color) };
            set(cr, col, 1.0);
            for (row, line) in rows.iter().enumerate() {
                for (i, ch) in line.chars().enumerate() {
                    if ch == 'X' {
                        cr.rectangle(x + dx + i as f64 * cell, y0 + lift + dy + row as f64 * cell, cell, cell);
                    }
                }
            }
            let _ = cr.fill();
        }
        if d {
            // sprinkles on the d's bowl
            for (i, (sx, sy)) in [(1.0, 3.0), (3.0, 5.0), (0.0, 5.0)].iter().enumerate() {
                set(cr, Rgb::hex(PALETTE[(i * 2 + 2) % PALETTE.len()]).unwrap_or(c.icing), 1.0);
                cr.rectangle(x + sx * cell, y0 + lift + sy * cell, cell, cell);
                let _ = cr.fill();
            }
        }
        x += (rows[0].len() as f64 + 1.0) * cell;
    }
}

// A QR code as a texture: dark modules on white, `module` pixels each, with a
// quiet zone of four modules.
pub fn qr_texture(text: &str, module: usize) -> Option<gdk::MemoryTexture> {
    let code = qrcode::QrCode::new(text.as_bytes()).ok()?;
    let n = code.width();
    let colors = code.to_colors();
    let quiet = 4;
    let side = (n + 2 * quiet) * module;
    let mut px = vec![255u8; side * side * 4];
    for y in 0..n {
        for x in 0..n {
            if colors[y * n + x] == qrcode::Color::Dark {
                for py in 0..module {
                    for pxl in 0..module {
                        let i = (((y + quiet) * module + py) * side + (x + quiet) * module + pxl) * 4;
                        px[i] = 0x0B;
                        px[i + 1] = 0x1A;
                        px[i + 2] = 0x12;
                    }
                }
            }
        }
    }
    let bytes = glib::Bytes::from_owned(px);
    Some(gdk::MemoryTexture::new(side as i32, side as i32, gdk::MemoryFormat::R8g8b8a8, &bytes, side * 4))
}
