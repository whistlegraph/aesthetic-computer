//! Port of rax/sky.mjs (the day's colours, the air, the stars) and
//! rax/sky-dome.mjs (the dome's four layers: bands, stars, sun and moon,
//! skyline), with paint.mjs's `model` quads and `tint`. The recording does not
//! keep the dome (the recorder leaves out what is drawn with `bends` off), so
//! it is rebuilt here from the recorded phase, as export/webgpu.mjs rebuilds it.
use std::f64::consts::PI;

pub const STEPS: f64 = 480.0;

/// sky.mjs `stepOf`.
pub fn step_of(t: f64) -> u32 {
    ((t * STEPS).floor() as i64).rem_euclid(STEPS as i64) as u32
}

type V3 = [f64; 3];

/// sky.mjs `mix` (also exported as `blend`): colours as 0xRRGGBB, rounded a channel.
pub fn mix(a: u32, b: u32, k: f64) -> u32 {
    let ch = |shift: u32| -> u32 {
        let x = ((a >> shift) & 255) as f64;
        let y = ((b >> shift) & 255) as f64;
        // (Math.round: halves go up.)
        ((x + (y - x) * k + 0.5).floor() as i64 as u32) & 0xffff_ffff
    };
    (ch(16) << 16) | (ch(8) << 8) | ch(0)
}

/// paint.mjs `tint`.
pub fn tint(color: u32, light: f64) -> u32 {
    let ch = |shift: u32| -> u32 { ((((color >> shift) & 255) as f64) * light + 0.5).floor() as u32 };
    (ch(16) << 16) | (ch(8) << 8) | ch(0)
}

/// paint.mjs `rgb`.
pub fn rgb(color: u32) -> [f32; 3] {
    [(((color >> 16) & 255) as f64 / 255.0) as f32, (((color >> 8) & 255) as f64 / 255.0) as f32, ((color & 255) as f64 / 255.0) as f32]
}

pub struct Sky {
    pub zenith: u32,
    pub mid: u32,
    pub horizon: u32,
    pub sun: V3,
    pub moon: V3,
    pub sun_color: u32,
    pub day: bool,
    pub stars: f64,
}

struct Key {
    zenith: u32,
    mid: u32,
    horizon: u32,
}
const NIGHT: Key = Key { zenith: 0x0b0d1a, mid: 0x11152a, horizon: 0x1a1f3a };
const DAWN: Key = Key { zenith: 0x3b4a7a, mid: 0xd98a8a, horizon: 0xffc48a };
const DAY: Key = Key { zenith: 0x6fa8e6, mid: 0x9ec4e9, horizon: 0xcfe3f5 };
const DUSK: Key = Key { zenith: 0x2f3566, mid: 0xc86a8a, horizon: 0xff9e6a };
const KEYS: [(f64, &Key); 8] = [(0.0, &NIGHT), (0.21, &NIGHT), (0.25, &DAWN), (0.31, &DAY), (0.69, &DAY), (0.75, &DUSK), (0.79, &NIGHT), (1.0, &NIGHT)];

/// sky.mjs `skyAt`.
pub fn sky_at(t: f64) -> Sky {
    let mut k = 0;
    while k < KEYS.len() - 2 && t >= KEYS[k + 1].0 {
        k += 1;
    }
    let (t0, a) = KEYS[k];
    let (t1, b) = KEYS[k + 1];
    let f = ((t - t0) / (t1 - t0)).max(0.0).min(1.0);
    let angle = 2.0 * PI * (t - 0.25);
    let raw = [angle.cos(), angle.sin() * 0.85, -angle.sin() * 0.5];
    let length = (raw[0] * raw[0] + raw[1] * raw[1] + raw[2] * raw[2]).sqrt();
    let sun = [raw[0] / length, raw[1] / length, raw[2] / length];
    let high = (sun[1] / 0.5).max(0.0).min(1.0);
    Sky {
        zenith: mix(a.zenith, b.zenith, f),
        mid: mix(a.mid, b.mid, f),
        horizon: mix(a.horizon, b.horizon, f),
        sun,
        moon: [-sun[0], -sun[1], -sun[2]],
        sun_color: mix(0xff8a4a, 0xfff4c8, high),
        day: t >= 0.25 && t < 0.75,
        stars: ((-sun[1] - 0.05) / 0.2).max(0.0).min(1.0),
    }
}

/// sky.mjs `airColor`: the sky's colour along a unit direction.
pub fn air_color(sky: &Sky, d: V3) -> u32 {
    let ease = |v: f64| {
        let t = v.max(0.0).min(1.0);
        t * t * (3.0 - 2.0 * t)
    };
    let e = d[1].max(-1.0).min(1.0).asin();
    let mut c = mix(sky.horizon, sky.mid, ease(e / 0.42));
    c = mix(c, sky.zenith, ease((e - 0.12) / 1.15));
    let up = (sky.sun[1] / 0.5).max(0.0).min(1.0);
    let lit = ((sky.sun[1] + 0.15) / 0.25).max(0.0).min(1.0);
    if sky.day {
        c = mix(c, 0xffffff, 0.16 * lit * (1.0 - ease(e / 0.14)));
    }
    if lit > 0.0 {
        let to_sun = (d[0] * sky.sun[0] + d[1] * sky.sun[1] + d[2] * sky.sun[2]).max(0.0);
        let low = 1.0 - up;
        let wide = to_sun.powf(10.0 - 6.0 * low) * (0.2 + 0.4 * low);
        let tight = to_sun.powi(90) * 0.5;
        c = mix(c, sky.sun_color, ((wide * (1.0 - ease(e / 1.3) * 0.6) + tight) * lit).min(0.85));
    }
    if sky.stars > 0.3 && sky.moon[1] > -0.1 {
        let to_moon = (d[0] * sky.moon[0] + d[1] * sky.moon[1] + d[2] * sky.moon[2]).max(0.0);
        c = mix(c, 0x8f9bd0, to_moon.powi(40) * 0.22);
    }
    c
}

struct Star {
    d: V3,
    size: f64,
    bright: bool,
}

/// sky.mjs `stars`: the same 160 for everyone.
fn stars() -> Vec<Star> {
    let mut seed: u32 = 0x5f3759df;
    let mut next = || {
        seed = seed.wrapping_mul(1664525).wrapping_add(1013904223);
        seed as f64 / 4294967296.0
    };
    (0..160)
        .map(|_| {
            let turn = next() * PI * 2.0;
            let y = 0.08 + next() * 0.9;
            let flat = (1.0 - y * y).sqrt();
            let size = 5.0 + next() * 6.0;
            let bright = next() > 0.7;
            Star { d: [turn.cos() * flat, y, turn.sin() * flat], size, bright }
        })
        .collect()
}

/// paint.mjs `model`'s buffer: six floats a corner, three corners a triangle.
#[derive(Default)]
struct Model(Vec<f32>);
impl Model {
    fn vertex(&mut self, p: V3, ink: u32) {
        let c = rgb(ink);
        self.0.extend_from_slice(&[p[0] as f32, p[1] as f32, p[2] as f32, c[0], c[1], c[2]]);
    }
    /// A quad a, b, c, d with a colour at each corner: the triangles a b c and a c d.
    fn quad(&mut self, a: V3, b: V3, c: V3, d: V3, ink: [u32; 4]) {
        self.vertex(a, ink[0]);
        self.vertex(b, ink[1]);
        self.vertex(c, ink[2]);
        self.vertex(a, ink[0]);
        self.vertex(c, ink[2]);
        self.vertex(d, ink[3]);
    }
}

const R: f64 = 2350.0;
const GROUND_FAR: u32 = 0x4a5060;
const DOWNTOWN: f64 = -PI / 2.0;

fn square(m: &mut Model, d: V3, size: f64, color: u32) {
    let flat = d[0].hypot(d[2]);
    let right = if flat != 0.0 { [d[2] / flat, 0.0, -d[0] / flat] } else { [1.0, 0.0, 0.0] };
    let up = [d[1] * right[2], d[2] * right[0] - d[0] * right[2], -d[1] * right[0]];
    let corner = |a: f64, b: f64| -> V3 {
        let mut p = [0.0; 3];
        for i in 0..3 {
            p[i] = d[i] * R + (right[i] * a + up[i] * b) * size / 2.0;
        }
        p
    };
    m.quad(corner(-1.0, -1.0), corner(1.0, -1.0), corner(1.0, 1.0), corner(-1.0, 1.0), [color; 4]);
}

/// sky-dome.mjs `skyDome(step)`: [bands, lights, discs, skyline], each a model.
pub fn sky_dome(step: u32) -> [Vec<f32>; 4] {
    let s = sky_at(step as f64 / STEPS);
    let n = 32;
    // The bands.
    let mut bands = Model::default();
    {
        let edges = [-PI / 2.0, -0.7, -0.4, -0.22, -0.12, -0.06, -0.025, 0.0, 0.03, 0.07, 0.12, 0.18, 0.26, 0.36, 0.5, 0.68, 0.9, 1.2, PI / 2.0];
        let at = |turn: f64, e: f64| -> V3 { [turn.cos() * R * e.cos(), R * e.sin(), turn.sin() * R * e.cos()] };
        let air = |turn: f64, e: f64| -> u32 {
            let e = e.max(0.0);
            air_color(&s, [turn.cos() * e.cos(), e.sin(), turn.sin() * e.cos()])
        };
        let ink = |turn: f64, e: f64| -> u32 {
            if e >= 0.0 {
                air(turn, e)
            } else {
                mix(air(turn, 0.0), tint(GROUND_FAR, 0.55 + 0.45 * (s.sun[1] + 0.2).max(0.0)), 0.72 * (-e / 0.4).powf(0.7).min(1.0))
            }
        };
        for b in 0..edges.len() - 1 {
            let (lo, hi) = (edges[b], edges[b + 1]);
            for k in 0..n {
                let t0 = (k as f64 / n as f64) * PI * 2.0;
                let t1 = ((k + 1) as f64 / n as f64) * PI * 2.0;
                bands.quad(at(t0, lo), at(t1, lo), at(t1, hi), at(t0, hi), [ink(t0, lo), ink(t1, lo), ink(t1, hi), ink(t0, hi)]);
            }
        }
    }
    // The stars.
    let mut lights = Model::default();
    if s.stars > 0.3 {
        for star in stars() {
            square(&mut lights, star.d, star.size, if star.bright { 0xffffff } else { 0xa9b8e6 });
        }
    }
    // The sun and the moon.
    let mut discs = Model::default();
    if s.sun[1] > -0.12 {
        square(&mut discs, s.sun, 150.0, s.sun_color);
    }
    if s.moon[1] > -0.12 {
        square(&mut discs, s.moon, 110.0, 0xe9edf6);
    }
    // The skyline.
    let mut skyline = Model::default();
    {
        const TALL: f64 = 2.2;
        const WIDE: f64 = 1.8;
        const LOW: f64 = -0.03;
        let at = |turn: f64, e0: f64| -> V3 {
            let e = if e0 > 0.0 { e0 * TALL } else { e0 };
            [turn.cos() * R * e.cos(), R * e.sin(), turn.sin() * R * e.cos()]
        };
        let haze = |turn: f64| air_color(&s, [turn.cos(), 0.0, turn.sin()]);
        let rnd = |k: f64| {
            let v = (k * 127.1 + 311.7).sin() * 43758.5453;
            v - v.floor()
        };
        let light = 0.35 + 0.65 * (s.sun[1] + 0.25).max(0.0).min(1.0);
        let night = s.stars > 0.3;
        let slab = |m: &mut Model, t0: f64, t1: f64, lo: f64, hi: f64, ink: u32| m.quad(at(t0, lo), at(t1, lo), at(t1, hi), at(t0, hi), [ink; 4]);
        let ridge = |t: f64| 0.022 + 0.014 * (t * 3.0 + 1.3).sin() + 0.008 * (t * 7.0 + 0.4).sin() + 0.005 * (t * 17.0 + 2.1).sin() + 0.012 * (t - DOWNTOWN).cos().max(0.0);
        let big = 96;
        for k in 0..big {
            let t0 = (k as f64 / big as f64) * PI * 2.0;
            let t1 = ((k + 1) as f64 / big as f64) * PI * 2.0;
            let c0 = mix(haze(t0), tint(0x4b5568, light), 0.55);
            let c1 = mix(haze(t1), tint(0x4b5568, light), 0.55);
            skyline.quad(at(t0, LOW), at(t1, LOW), at(t1, ridge(t1)), at(t0, ridge(t0)), [c0, c1, c1, c0]);
        }
        #[derive(PartialEq)]
        enum Top {
            None,
            Crown,
            Spire,
            Steps,
        }
        let tower = |m: &mut Model, t: f64, w: f64, h: f64, k: f64, top: Top| {
            let w = w * WIDE;
            let ink = mix(haze(t), tint(if k % 3.0 != 0.0 { 0x232833 } else { 0x2e3442 }, light), 0.84);
            let (t0, t1) = (t - w / 2.0, t + w / 2.0);
            slab(m, t0, t1, LOW, h, ink);
            if top == Top::Crown {
                slab(m, t0 + w * 0.12, t1 - w * 0.12, h, h + 0.006, ink);
                slab(m, t0 + w * 0.3, t1 - w * 0.3, h + 0.006, h + 0.010, ink);
            }
            if top == Top::Spire {
                slab(m, t0 + w * 0.2, t1 - w * 0.2, h, h + 0.005, ink);
                slab(m, t - 0.0012, t + 0.0012, h + 0.005, h + 0.026, ink);
            }
            if top == Top::Steps {
                slab(m, t0 + w * 0.18, t1 - w * 0.18, h, h + 0.007, ink);
                slab(m, t0 + w * 0.34, t1 - w * 0.34, h + 0.007, h + 0.014, ink);
                slab(m, t - 0.001, t + 0.001, h + 0.014, h + 0.019, ink);
            }
            if night {
                let rows = (h / 0.008).floor() as i64;
                for row in 0..rows {
                    for col in 0..2 {
                        let (row, col) = (row as f64, col as f64);
                        if rnd(k * 31.0 + row * 7.0 + col) > 0.45 {
                            let x = t0 + w * (0.2 + col * 0.42);
                            let y = 0.004 + row * 0.008;
                            slab(m, x, x + w * 0.18, y, y + 0.003, if rnd(k + row) > 0.5 { 0xffd98a } else { 0xbfd4ff });
                        }
                    }
                }
            }
        };
        let cluster = |m: &mut Model, centre: f64, wide: f64, count: u32, tall: f64, seed: f64| {
            for k in 0..count {
                let k = k as f64;
                let u = rnd(seed + k) * 2.0 - 1.0;
                let mid = 1.0 - u.abs();
                tower(m, centre + u * wide, 0.007 + rnd(seed + k * 3.0) * 0.008, 0.012 + tall * mid * mid * (0.45 + 0.55 * rnd(seed + k * 5.0)), seed + k, Top::None);
            }
        };
        for k in 0..70 {
            let k = k as f64;
            tower(&mut skyline, rnd(900.0 + k) * PI * 2.0, 0.008 + rnd(950.0 + k) * 0.01, 0.008 + rnd(990.0 + k) * 0.012, 900.0 + k, Top::None);
        }
        cluster(&mut skyline, DOWNTOWN, 0.3, 26, 0.075, 100.0);
        tower(&mut skyline, DOWNTOWN - 0.02, 0.016, 0.098, 1.0, Top::Crown);
        tower(&mut skyline, DOWNTOWN + 0.035, 0.014, 0.092, 2.0, Top::Spire);
        tower(&mut skyline, DOWNTOWN + 0.34, 0.02, 0.04, 4.0, Top::Steps);
        cluster(&mut skyline, DOWNTOWN - 1.25, 0.11, 9, 0.045, 300.0);
    }
    [bands.0, lights.0, discs.0, skyline.0]
}
