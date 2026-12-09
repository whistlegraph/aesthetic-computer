// theme.rs — NCCd's colours, as the Mac app has them (Sources/UI.swift, Theme).
//
// The window is flat planes of colour, edge to edge: the rail, the sheet (a
// wash of the open place's colour), the wiki. Dark is not black. Every colour
// is a light/dark pair; GTK gets one stylesheet for the theme in use, made
// again when the theme or the zoom changes.

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Rgb(pub f64, pub f64, pub f64);

impl Rgb {
    pub fn hex(h: &str) -> Option<Rgb> {
        let h = h.trim_start_matches('#');
        if h.len() != 6 {
            return None;
        }
        let v = u32::from_str_radix(h, 16).ok()?;
        Some(Rgb(((v >> 16) & 255) as f64 / 255.0, ((v >> 8) & 255) as f64 / 255.0, (v & 255) as f64 / 255.0))
    }
    fn of(h: &str) -> Rgb {
        Rgb::hex(h).unwrap_or(Rgb(1.0, 0.0, 1.0))
    }
    pub fn css(&self) -> String {
        let c = |v: f64| (v.clamp(0.0, 1.0) * 255.0).round() as u8;
        format!("#{:02x}{:02x}{:02x}", c(self.0), c(self.1), c(self.2))
    }
    // `f` of the way from this colour to `other`.
    pub fn blend(&self, f: f64, other: Rgb) -> Rgb {
        Rgb(self.0 + (other.0 - self.0) * f, self.1 + (other.1 - self.1) * f, self.2 + (other.2 - self.2) * f)
    }
    fn luminance(&self) -> f64 {
        let lin = |v: f64| if v <= 0.03928 { v / 12.92 } else { ((v + 0.055) / 1.055).powf(2.4) };
        0.2126 * lin(self.0) + 0.7152 * lin(self.1) + 0.0722 * lin(self.2)
    }
}

// The club's own colours, for a place that has none: site green and cyan, the
// orange dot of NELA.Computer, the pencil blue, pink, violet.
pub const PALETTE: [&str; 6] = ["00D080", "00C4FD", "F07C00", "0A84C1", "E0127F", "9932CC"];

// The same pick as the Mac app's, so a circle has the same colour on both.
pub fn circle_color(title: &str) -> Rgb {
    let mut n: i64 = 0;
    for c in title.chars() {
        n = (n * 31 + c as i64) % 9973;
    }
    Rgb::of(PALETTE[(n as usize) % PALETTE.len()])
}

// Dark ink or white, whichever reads better on this colour (by WCAG contrast).
pub fn on(c: Rgb) -> Rgb {
    let l = c.luminance();
    let dark = 0.012;
    if (l + 0.05) / (dark + 0.05) >= 1.05 / (l + 0.05) {
        Rgb::of("0B1A12")
    } else {
        Rgb(1.0, 1.0, 1.0)
    }
}

// Every named colour for one theme.
#[derive(Clone, Copy)]
pub struct Colors {
    pub dark: bool,
    pub rail: Rgb,
    pub paper: Rgb,
    pub ink: Rgb,
    pub me: Rgb,
    pub word: Rgb,
    pub link: Rgb,
    pub wiki: Rgb,
    pub code: Rgb,
    pub search: Rgb,
    pub login: Rgb,
    pub icing: Rgb,
    pub dough: Rgb,
    pub yellow: Rgb,
    pub on_yellow: Rgb,
}

impl Colors {
    pub fn new(dark: bool) -> Colors {
        let pair = |light: &str, d: &str| Rgb::of(if dark { d } else { light });
        Colors {
            dark,
            rail: pair("BFE8CF", "0B3A4A"),
            paper: pair("F4FBF6", "123F47"),
            ink: pair("1B2B22", "E4FBEF"),
            me: pair("2E7D4F", "00D080"),
            word: pair("006888", "00D080"),
            link: pair("0030B0", "FFE066"),
            wiki: pair("6B4FD8", "8E6BFF"),
            code: pair("F2924A", "C96A22"),
            search: pair("F2A93B", "E0932A"),
            login: pair("9FB2C8", "5B6E86"),
            icing: pair("3CCBF0", "6FE3FF"),
            dough: pair("E6B873", "D9A562"),
            yellow: Rgb::of("F3D34A"),
            on_yellow: Rgb::of("1B2B22"),
        }
    }

    // A place's colour as a full plane: mostly its own hue, light enough (or
    // in the dark theme deep enough) to read text on.
    pub fn wash(&self, c: Rgb) -> Rgb {
        if self.dark {
            c.blend(0.66, Rgb::of("0A1C26"))
        } else {
            c.blend(0.74, Rgb(1.0, 1.0, 1.0))
        }
    }

    // A name's colour, made legible on any wash.
    pub fn legible(&self, c: Rgb) -> Rgb {
        if self.dark {
            c.blend(0.35, Rgb(1.0, 1.0, 1.0))
        } else {
            c.blend(0.45, Rgb(0.0, 0.0, 0.0))
        }
    }
}

// The stylesheet. `places` are (css key, colour) for every place with a tab.
pub fn stylesheet(c: &Colors, zoom: f64, places: &[(String, Rgb)]) -> String {
    let px = (13.0 * zoom).round().max(8.0);
    let ink = c.ink.css();
    let faint = if c.dark { "rgba(210,243,225,0.62)" } else { "rgba(27,43,34,0.62)" };
    let chip = if c.dark { "rgba(0,0,0,0.22)" } else { "rgba(255,255,255,0.55)" };
    let mut s = format!(
        r#"
window.nccd, window.nccd * {{ font-family: "Atkinson Hyperlegible Mono", "JetBrains Mono", "DejaVu Sans Mono", monospace; font-size: {px}px; }}
window.nccd {{ background-color: {paper}; color: {ink}; }}
window.nccd headerbar {{ background-color: {rail}; color: {ink}; box-shadow: none; border: none; min-height: 34px; }}
window.nccd headerbar .title {{ font-weight: bold; }}
.rail {{ background-color: {rail}; }}
.rail .logo {{ padding: 10px 12px 12px 12px; background: none; border-radius: 0; box-shadow: none; }}
.rail button.row {{ background: none; border-radius: 0; padding: 5px 12px; color: {ink}; box-shadow: none; min-height: 0; font-weight: normal; }}
.rail button.row:hover {{ background-color: rgba(127,127,127,0.14); }}
.rail button.row.off {{ opacity: 0.45; }}
.rail button.row.open {{ font-weight: bold; }}
.rail button.foot {{ padding: 8px 12px; }}
.rail .update {{ background-color: {yellow}; color: {on_yellow}; font-weight: bold; }}
.chip {{ min-width: 10px; min-height: 10px; border-radius: 2px; }}
.badge {{ background-color: {yellow}; color: {on_yellow}; border-radius: 3px; padding: 0 5px; font-weight: bold; }}
.faint {{ color: {faint}; }}
.me {{ color: {me}; }}
.sheet-head {{ padding: 10px 12px 8px 12px; }}
.sheet-head .title {{ font-weight: bold; }}
list.ledger, list.ledger row, list.found, list.found row {{ background: none; color: inherit; }}
list.ledger row {{ padding: 3px 12px; }}
list.found row {{ padding: 6px 12px; }}
list.ledger row:hover, list.found row:hover {{ background-color: rgba(127,127,127,0.08); }}
.who {{ font-weight: bold; }}
.day {{ padding: 10px 0 2px 0; font-weight: bold; }}
.quote {{ border-left: 3px solid {faint}; padding-left: 6px; font-style: italic; }}
.pending {{ opacity: 0.5; }}
.reacts {{ padding-top: 1px; }}
.file {{ background-color: {chip}; border-radius: 3px; padding: 2px 8px; box-shadow: none; color: inherit; }}
.preview {{ background-color: {chip}; border-radius: 3px; padding: 6px 8px; }}
.composer {{ padding: 6px 12px 10px 12px; }}
.composer entry {{ background-color: {chip}; color: {ink}; border: none; border-radius: 3px; min-height: 32px; box-shadow: none; outline: none; }}
.composer button {{ min-height: 32px; min-width: 40px; border-radius: 3px; background-color: {icing}; color: #0B1A12; box-shadow: none; }}
.status {{ padding: 0 12px; }}
.token {{ border-radius: 4px; padding: 3px 9px; font-weight: bold; box-shadow: none; min-height: 0; }}
.token.unread {{ outline: 2px solid white; outline-offset: -2px; }}
.token.quiet {{ opacity: 0.55; }}
.bubble {{ border-radius: 3px; padding: 3px 7px; background-color: {chip}; box-shadow: none; min-height: 0; font-weight: normal; }}
.gate {{ border-radius: 0; padding: 24px; box-shadow: none; }}
.gate .big {{ font-weight: bold; font-size: {big}px; }}
.signal {{ background-color: #3A76F0; color: white; }}
.ncc {{ background-color: {word}; color: {on_word}; }}
.qr {{ background-color: white; padding: 12px; border-radius: 4px; }}
button.gate-alt {{ padding: 2px 4px; min-height: 0; }}
button.gate-alt label {{ color: {faint}; font-size: 0.85em; font-weight: normal; }}
button.gate-alt:hover label {{ text-decoration: underline; }}
list.mentions {{ background-color: {chip_bg}; border-radius: 3px; padding: 2px; }}
list.mentions row {{ padding: 2px 10px; background: none; color: inherit; }}
list.mentions row:first-child {{ background-color: rgba(127,127,127,0.25); }}
"#,
        paper = c.paper.css(),
        rail = c.rail.css(),
        me = c.me.css(),
        icing = c.icing.css(),
        word = c.word.css(),
        on_word = on(c.word).css(),
        yellow = c.yellow.css(),
        on_yellow = c.on_yellow.css(),
        big = (px * 1.25).round(),
        chip_bg = if c.dark { "#0b2730" } else { "#ffffff" },
    );
    for (key, color) in places {
        let wash = c.wash(*color);
        s.push_str(&format!(
            ".wash-{key}, .rail button.row.wash-{key} {{ background-color: {w}; color: {ink}; }}\n.chip-{key} {{ background-color: {c}; }}\n.tok-{key} {{ background-color: {c}; color: {on}; }}\n",
            w = wash.css(),
            c = color.css(),
            on = on(*color).css(),
        ));
    }
    s.push_str(&format!("label a, label link {{ color: {}; }}\n", c.link.css()));
    s
}
