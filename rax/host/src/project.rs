//! Port of rax/project.mjs `Projector`, as the WebGPU card host drives it
//! (`card` on: the world is drawn flat and `stretch` times wider, and the lens
//! bends the finished picture: lens-host.mjs). `draw` turns a model and its
//! pose into triangles in the picture (x, y in -1..1, depth, r, g, b) and the
//! 1/z stream beside them, exactly as the page hands them to the card.
//!
//! Ported: draw (the pose's turns: roll, then pitch, then yaw; the camera's
//! basis; the near-plane cut), put (the small planet's bend, the horizon, the
//! halving of long edges, the cut after bending), emit (the depth's two
//! ranges, `nearest`, the widening of slivers).
//! Left out, because a recording holds none of them: skins and textures,
//! mirrors (`reflect`), the sight-line cut (`look`), decay, the warp, the
//! orbit's light, `immersive`. The piece balls (`piecesOf`) only skip work.
use crate::planet::{bend, depth_range, hidden, sight, widest, Range, NEAR, SHARE, SPLIT};
use std::f64::consts::PI;

const BOW: f64 = 0.006;
const LAYER: f64 = 0.03;
const THIN: f64 = 0.002;
const PER_METRE: f64 = (2.0 * THIN) / 0.005;
const SIZED: f64 = 8e-4;
const POOL: usize = 65536;
/// project.mjs `SKY_SCALE`.
pub const SKY_SCALE: f64 = 0.97 * crate::planet::FAR / 2350.0;

/// project.mjs `layerBias`.
fn layer_bias(h: f64) -> f64 {
    if h < -LAYER || h > 0.04 {
        0.0
    } else if h <= 0.02 {
        PER_METRE * h
    } else {
        PER_METRE * (0.04 - h)
    }
}

/// view.mjs sets `projector.thin` from the sizes the card drew the world at.
#[derive(Clone, Copy)]
pub struct Thin {
    pub least: f64,
    pub facing: f64,
    pub fx: f64,
    pub fy: f64,
    pub fovea: f64,
    pub mx: f64,
    pub my: f64,
    pub cx: f64,
    pub cy: f64,
}

type Rgb = [f32; 3];

pub struct Projector {
    pub eye: [f64; 3],
    pub forward: [f64; 3],
    pub up: [f64; 3],
    pub right: [f64; 3],
    pub sx: f64,
    pub sy: f64,
    pub lens: f64,
    pub card: bool,
    pub stretch: f64,
    pub planet: f64,
    pub ground: f64,
    pub bends: bool,
    pub fine: f64,
    pub halvings: i32,
    pub thin: Option<Thin>,
    /// (false for the sky's layers: a layer of the sky shares out no one's depth)
    pub counts: bool,
    range: Range,
    nearest: f64,
    horizon: f64,
    /// The corners' colour records: a corner made by cutting or halving blends the two it lies between.
    attr: Vec<Rgb>,
    /// 18 floats a triangle: x y depth r g b at each corner (the scene's `vertices`).
    pub vertices: Vec<f32>,
    /// 12 floats a triangle: u/z v/z 1/z layer at each corner (the scene's `uvs`).
    pub uvs: Vec<f32>,
}

impl Projector {
    pub fn new() -> Projector {
        Projector {
            eye: [0.0; 3],
            forward: [0.0, 0.0, 1.0],
            up: [0.0, 1.0, 0.0],
            right: [1.0, 0.0, 0.0],
            sx: 1.0,
            sy: 1.0,
            lens: 0.0,
            card: true,
            stretch: 1.0,
            planet: 0.0,
            ground: 0.0,
            bends: true,
            fine: 0.0,
            halvings: 0,
            thin: None,
            counts: true,
            range: depth_range(0.0),
            nearest: 0.0,
            horizon: f64::INFINITY,
            attr: Vec::with_capacity(64),
            vertices: Vec::new(),
            uvs: Vec::new(),
        }
    }

    pub fn triangle_count(&self) -> usize {
        self.vertices.len() / 18
    }

    /// Once a frame, when the eye, the lens and the planet are set and before anything is drawn.
    pub fn frame(&mut self) {
        if self.nearest < f64::INFINITY {
            self.range = depth_range(self.nearest);
        }
        self.nearest = f64::INFINITY;
        self.horizon = if self.planet != 0.0 { sight(self.planet, self.eye[1] - self.ground, 0.0) } else { f64::INFINITY };
        self.vertices.clear();
        self.uvs.clear();
    }

    fn squeeze(&self, x: f64, y: f64) -> f64 {
        if self.lens != 0.0 {
            1.0 + (2.0 / (1.0 + (1.0 + x * x + y * y).sqrt()) - 1.0) * self.lens
        } else {
            1.0
        }
    }
    /// When the card bends the finished picture no corner is moved here.
    fn bend(&self, x: f64, y: f64) -> f64 {
        if self.card {
            1.0
        } else {
            self.squeeze(x, y)
        }
    }

    /// A new colour record, `t` of the way from record a to record b (a, when the pool is spent).
    fn mix(&mut self, a: usize, b: usize, t: f64) -> usize {
        if self.attr.len() >= POOL {
            return a;
        }
        let (ca, cb) = (self.attr[a], self.attr[b]);
        let mut c = [0f32; 3];
        for i in 0..3 {
            c[i] = (ca[i] as f64 + (cb[i] as f64 - ca[i] as f64) * t) as f32;
        }
        self.attr.push(c);
        self.attr.len() - 1
    }

    /// project.mjs `unseen`: is all of this model out of the picture (over the horizon, past the far side of the
    /// ball, off to one side of where the eye looks, or over the land with the eye under it)? By the ball round its corners.
    fn unseen(&self, v: &[f32], pose: [f64; 7]) -> bool {
        let [x, y, z, yaw, pitch, scale, roll] = pose;
        // (planet.mjs `ballOf`.)
        let (mut lo, mut hi) = ([f64::INFINITY; 3], [f64::NEG_INFINITY; 3]);
        for c in v.chunks_exact(6) {
            for k in 0..3 {
                let p = c[k] as f64;
                if p < lo[k] {
                    lo[k] = p;
                }
                if p > hi[k] {
                    hi[k] = p;
                }
            }
        }
        let ball = [(lo[0] + hi[0]) / 2.0, (lo[1] + hi[1]) / 2.0, (lo[2] + hi[2]) / 2.0];
        let ball_r = ((hi[0] - lo[0]).powi(2) + (hi[1] - lo[1]).powi(2) + (hi[2] - lo[2]).powi(2)).sqrt() / 2.0;
        let (e, f) = (self.eye, self.forward);
        let (lx, ly, lz) = (ball[0] * scale, ball[1] * scale, ball[2] * scale);
        let (cr, sr, cp, sp, cy, sy) = (roll.cos(), roll.sin(), pitch.cos(), pitch.sin(), yaw.cos(), yaw.sin());
        let (rx, ry) = (lx * cr - ly * sr, lx * sr + ly * cr);
        let (py, pz) = (ry * cp - lz * sp, ry * sp + lz * cp);
        let (ox, oz) = (rx * cy + pz * sy, -rx * sy + pz * cy);
        let (mut wx, mut wy, mut wz) = (ox + x - e[0], py + y - e[1], oz + z - e[2]);
        let mut r = ball_r * scale.abs();
        let round = self.planet != 0.0 && self.bends;
        if round {
            let big = self.planet;
            let high = e[1] - self.ground;
            let up = wy + high;
            // From inside the planet nothing that stands wholly over the land is seen: the land is in the way.
            if high < 0.0 && pitch == 0.0 && roll == 0.0 && y + lo[1] * scale - self.ground > 0.05 && scale > 0.0 {
                return true;
            }
            if self.horizon < f64::INFINITY && hidden(big, high, wx.hypot(wz), up, r) {
                return true;
            }
            [wx, wy, wz] = bend(wx, up, wz, big, high);
            if up + r > 0.0 {
                r *= 1.0 + (up + r) / big;
            }
        }
        let stretch = if self.card { if self.stretch != 0.0 { self.stretch } else { 1.0 } } else { 1.0 };
        if !round && (self.card || self.lens == 0.0) {
            // A sphere outside any plane of the flat camera can be skipped before touching its triangles.
            let zz = wx * f[0] + wy * f[1] + wz * f[2];
            if zz + r < NEAR {
                return true;
            }
            let (right, up) = (self.right, self.up);
            let (sx, sy) = (self.sx * stretch, self.sy * stretch);
            let xx = (wx * right[0] + wy * right[1] + wz * right[2]) * sx;
            let yy = (wx * up[0] + wy * up[1] + wz * up[2]) * sy;
            let (dx, dy) = (xx.abs() - zz, yy.abs() - zz);
            return (dx > 0.0 && dx * dx > r * r * (sx * sx + 1.0)) || (dy > 0.0 && dy * dy > r * r * (sy * sy + 1.0));
        }
        let far = (wx * wx + wy * wy + wz * wz).sqrt();
        if far <= r {
            return false;
        }
        // (project.mjs `wide`: the widest angle off straight ahead still in the picture.)
        let reach = (1.0 / (self.sx * stretch)).hypot(1.0 / (self.sy * stretch));
        let a = widest(reach, if self.card { 0.0 } else { self.lens }) + (r / far).asin();
        a < PI && (wx * f[0] + wy * f[1] + wz * f[2]) / far < a.cos()
    }

    /// project.mjs `draw(vertices, x, y, z, yaw, pitch, scale, roll)`.
    pub fn draw(&mut self, v: &[f32], pose: [f64; 7]) {
        let [x, y, z, yaw, pitch, scale, roll] = pose;
        let (cy, sy) = (yaw.cos(), yaw.sin());
        let (cp, sp) = (pitch.cos(), pitch.sin());
        let (cr, sr) = (roll.cos(), roll.sin());
        let (f, r, u, eye) = (self.forward, self.right, self.up, self.eye);
        let near = NEAR;
        if v.len() >= 216 && self.unseen(v, pose) {
            return; // (a dozen triangles and up: fewer are as soon drawn as asked about)
        }
        let planet = self.planet != 0.0;
        let whole = planet && self.bends && eye[1] < self.ground;
        let halvings = if (self.lens != 0.0 && !self.card) || planet { if self.halvings != 0 { self.halvings } else { 7 } } else { 0 };
        // Roll, pitch, yaw and the camera's basis, composed once for the model.
        let mut m = [0f64; 12];
        let (dx, dy, dz) = (x - eye[0], y - eye[1], z - eye[2]);
        for row in 0..3 {
            let axis = if row == 0 { r } else if row == 1 { u } else { f };
            let (a0, a2) = (axis[0], axis[2]);
            let across = a0 * cy - a2 * sy;
            let ahead = a0 * sy + a2 * cy;
            let up = axis[1] * cp + ahead * sp;
            let k = row * 4;
            m[k] = (across * cr + up * sr) * scale;
            m[k + 1] = (up * cr - across * sr) * scale;
            m[k + 2] = (ahead * cp - axis[1] * sp) * scale;
            m[k + 3] = dx * axis[0] + dy * axis[1] + dz * axis[2];
        }
        // (A recorded model is a Float32Array with no skin, and there is no decay: `still` is `flat`.)
        let flat = halvings == 0 && (self.card || self.lens == 0.0);
        let stretch = if self.card { if self.stretch != 0.0 { self.stretch } else { 1.0 } } else { 1.0 };
        let (scale_x, scale_y) = (self.sx * stretch, self.sy * stretch);
        let mut a = [[0f64; 3]; 3];
        let mut i = 0;
        while i + 18 <= v.len() {
            for j in 0..3 {
                let k = i + j * 6;
                let (lx, ly, lz) = (v[k] as f64, v[k + 1] as f64, v[k + 2] as f64);
                a[j] = [
                    lx * m[0] + ly * m[1] + lz * m[2] + m[3],
                    lx * m[4] + ly * m[5] + lz * m[6] + m[7],
                    lx * m[8] + ly * m[9] + lz * m[10] + m[11],
                ];
            }
            let colours: [Rgb; 3] = [[v[i + 3], v[i + 4], v[i + 5]], [v[i + 9], v[i + 10], v[i + 11]], [v[i + 15], v[i + 16], v[i + 17]]];
            i += 18;
            let (z0, z1, z2) = (a[0][2], a[1][2], a[2][2]);
            if !whole && z0 < near && z1 < near && z2 < near {
                continue;
            }
            if flat && z0 >= near && z1 >= near && z2 >= near {
                let (ax, ay) = (a[0][0] * scale_x / z0, a[0][1] * scale_y / z0);
                let (bx, by) = (a[1][0] * scale_x / z1, a[1][1] * scale_y / z1);
                let (cx, cy2) = (a[2][0] * scale_x / z2, a[2][1] * scale_y / z2);
                if (ax < -1.0 && bx < -1.0 && cx < -1.0) || (ax > 1.0 && bx > 1.0 && cx > 1.0) || (ay < -1.0 && by < -1.0 && cy2 < -1.0) || (ay > 1.0 && by > 1.0 && cy2 > 1.0) {
                    continue;
                }
                self.emit([ax, ay, z0], [bx, by, z1], [cx, cy2, z2], colours, 1.0);
                continue;
            }
            // The triangle's three corners: records 0, 1 and 2.
            self.attr.clear();
            self.attr.extend_from_slice(&colours);
            if whole || (z0 >= near && z1 >= near && z2 >= near) {
                self.put(a, [0, 1, 2], halvings);
                continue;
            }
            // Only triangles that straddle the near plane need a clipping polygon.
            let mut b: Vec<[f64; 3]> = Vec::with_capacity(5);
            let mut ba: Vec<usize> = Vec::with_capacity(5);
            for j in 0..3 {
                let prev = (j + 2) % 3;
                let inside = a[j][2] >= near;
                let was = a[prev][2] >= near;
                if inside != was {
                    let t = (near - a[prev][2]) / (a[j][2] - a[prev][2]);
                    ba.push(self.mix(prev, j, t));
                    b.push([a[prev][0] + (a[j][0] - a[prev][0]) * t, a[prev][1] + (a[j][1] - a[prev][1]) * t, near]);
                }
                if inside {
                    ba.push(j);
                    b.push(a[j]);
                }
            }
            // What is left of the triangle, as a fan.
            let mut j = 1;
            while j + 1 < b.len() {
                self.put([b[0], b[j], b[j + 1]], [ba[0], ba[j], ba[j + 1]], halvings);
                j += 1;
            }
        }
    }

    /// One triangle in the eye's own space (right, up, ahead), put on the screen in its colours.
    fn put(&mut self, p: [[f64; 3]; 3], k: [usize; 3], depth: i32) {
        let near = NEAR;
        let stretch = if self.card { if self.stretch != 0.0 { self.stretch } else { 1.0 } } else { 1.0 };
        let (sx, sy) = (self.sx * stretch, self.sy * stretch);
        let f = p; // the flat corners: what is passed on to the halves
        let mut q = p; // each bent here
        let mut bow = 0.0;
        let mut r = [0f64; 3]; // each corner's own distance from the ball's middle
        let mut flat = 0.0;
        let mut g = [0f64; 3]; // lying on the land: how far the eye stands off the land at each corner
        let mut d = [0f64; 3]; // how much nearer each corner is written than it is
        let mut w = [false; 3]; // edges that run too far round the ball to be judged by their ends
        if self.planet != 0.0 && self.bends {
            let big = self.planet;
            let e = self.eye[1] - self.ground;
            let (ux, uy, uz) = (self.right[1], self.up[1], self.forward[1]);
            let mut gone = 0;
            let (mut nearby, mut reach, mut top, mut low) = (f64::INFINITY, 0f64, f64::NEG_INFINITY, f64::INFINITY);
            for c in 0..3 {
                let [x, y, z] = p[c];
                let h = x * ux + y * uy + z * uz;
                let dd = (x * x + y * y + z * z - h * h).max(0.0).sqrt();
                if dd > PI * big {
                    gone += 1;
                }
                if dd < nearby {
                    nearby = dd;
                }
                if dd > reach {
                    reach = dd;
                }
                if h + e > top {
                    top = h + e;
                }
                if h + e < low {
                    low = h + e;
                }
                let turn = PI.min(dd / big);
                let out = big + h + e;
                let along = if dd > 1e-6 { (out * turn.sin()) / dd } else { out / big };
                let lift = out * turn.cos() - big - e;
                q[c] = [(x - h * ux) * along + ux * lift, (y - h * uy) * along + uy * lift, (z - h * uz) * along + uz * lift];
                r[c] = out;
            }
            // Every corner over the horizon, or past the far side: is all of it?
            if gone == 3 || nearby > self.horizon {
                let mx = (f[0][0] + f[1][0] + f[2][0]) / 3.0;
                let my = (f[0][1] + f[1][1] + f[2][1]) / 3.0;
                let mz = (f[0][2] + f[1][2] + f[2][2]) / 3.0;
                let mh = mx * ux + my * uy + mz * uz;
                let mut wide = 0f64;
                for c in 0..3 {
                    let (vx, vy, vz) = (f[c][0] - mx, f[c][1] - my, f[c][2] - mz);
                    let vh = vx * ux + vy * uy + vz * uz;
                    wide = wide.max(vx * vx + vy * vy + vz * vz - vh * vh);
                }
                let off = (mx * mx + my * my + mz * mz - mh * mh).max(0.0).sqrt() - wide.sqrt();
                let limit = (PI * big).min(if self.horizon < f64::INFINITY { self.horizon + if top > 0.0 { (2.0 * top * big).sqrt() } else { 0.0 } } else { f64::INFINITY });
                if off > limit {
                    return;
                }
            }
            if reach > big / 4.0 && depth > 0 {
                let most = (big * big) / 4.0;
                let long = |a: usize, b: usize| {
                    (f[a][0] - f[b][0]).powi(2) + (f[a][1] - f[b][1]).powi(2) + (f[a][2] - f[b][2]).powi(2) - (r[a] - r[b]).powi(2) > most
                };
                w = [long(0, 1), long(1, 2), long(2, 0)];
            }
            bow = (8.0 * big * BOW) / sy;
            if low < 0.04 && top > -LAYER {
                for c in 0..3 {
                    d[c] = layer_bias(r[c] - big);
                }
                if top <= LAYER && low >= -LAYER {
                    let cc = big + e;
                    flat = 8.0 * big * THIN;
                    for c in 0..3 {
                        let [x, y, z] = q[c];
                        g[c] = (x * x + y * y + z * z + cc * (x * ux + y * uy + z * uz)).abs() / r[c];
                    }
                }
            }
        }
        // A corner behind the eye: what is ahead of the near plane is kept, as three corners or four.
        let b = [q[0][2] < near, q[1][2] < near, q[2][2] < near];
        let behind = b[0] || b[1] || b[2];
        let wide = w[0] || w[1] || w[2];
        let mut s = [[0f64; 2]; 3]; // the corners in the picture
        let mut cut: Vec<[f64; 3]> = Vec::new();
        let mut cut_attr: Vec<usize> = Vec::new();
        let on_screen = |me: &Projector, c: [f64; 3]| -> [f64; 2] {
            let kk = me.bend(c[0] / c[2], c[1] / c[2]);
            [(c[0] * kk * sx) / c[2], (c[1] * kk * sy) / c[2]]
        };
        if !behind {
            for c in 0..3 {
                s[c] = on_screen(self, q[c]);
            }
            // Wholly off one side of the picture: not drawn.
            if !wide && ((s[0][0] < -1.0 && s[1][0] < -1.0 && s[2][0] < -1.0) || (s[0][0] > 1.0 && s[1][0] > 1.0 && s[2][0] > 1.0) || (s[0][1] < -1.0 && s[1][1] < -1.0 && s[2][1] < -1.0) || (s[0][1] > 1.0 && s[1][1] > 1.0 && s[2][1] > 1.0)) {
                return;
            }
        } else {
            if !wide && b[0] && b[1] && b[2] {
                return;
            }
            for c in 0..3 {
                if !b[c] {
                    s[c] = on_screen(self, q[c]);
                }
            }
            if !wide {
                for j in 0..3 {
                    let prev = (j + 2) % 3;
                    let (c, pc) = (q[j], q[prev]);
                    if (c[2] >= near) != (pc[2] >= near) {
                        let t = (near - pc[2]) / (c[2] - pc[2]);
                        cut_attr.push(self.mix(k[prev], k[j], t));
                        cut.push([pc[0] + (c[0] - pc[0]) * t, pc[1] + (c[1] - pc[1]) * t, near]);
                    }
                    if c[2] >= near {
                        cut_attr.push(k[j]);
                        cut.push(c);
                    }
                }
            }
            let kept = cut.len();
            let (mut left, mut right, mut low, mut high) = (0, 0, 0, 0);
            for c in cut.iter_mut() {
                let xy = on_screen(self, *c);
                c[0] = xy[0];
                c[1] = xy[1];
                if xy[0] < -1.0 {
                    left += 1;
                } else if xy[0] > 1.0 {
                    right += 1;
                }
                if xy[1] < -1.0 {
                    low += 1;
                } else if xy[1] > 1.0 {
                    high += 1;
                }
            }
            if !wide && (left == kept || right == kept || low == kept || high == kept) {
                return;
            }
        }
        if depth > 0 {
            // An edge is halved when it is long in the picture, when it would cut too far under the ball's round, and when it passes behind the eye.
            let fine = if self.fine != 0.0 { self.fine } else { 0.12 };
            let long = fine * fine;
            let mut e = [w[0] || b[0] != b[1], w[1] || b[1] != b[2], w[2] || b[2] != b[0]];
            for i in 0..3 {
                let j = (i + 1) % 3;
                if !e[i] && !b[i] {
                    let (u, v) = (s[i][0] - s[j][0], s[i][1] - s[j][1]);
                    if u * u + v * v > long {
                        e[i] = true;
                    } else if bow > 0.0 {
                        let (px, py, pz) = (q[i][0] - q[j][0], q[i][1] - q[j][1], q[i][2] - q[j][2]);
                        let o = r[i] - r[j];
                        let z = q[i][2].min(q[j][2]);
                        e[i] = px * px + py * py + pz * pz - o * o > if flat != 0.0 { flat * g[i].min(g[j]).max(0.03 * z) } else { bow * z };
                    }
                }
            }
            if e[0] || e[1] || e[2] {
                let mid = |a: [f64; 3], b: [f64; 3]| [(a[0] + b[0]) / 2.0, (a[1] + b[1]) / 2.0, (a[2] + b[2]) / 2.0];
                let (p0, p1, p2) = (f[0], f[1], f[2]);
                let (h0, h1, h2) = (mid(p0, p1), mid(p1, p2), mid(p2, p0));
                let dd = depth - 1;
                let (k0, k1, k2) = (k[0], k[1], k[2]);
                let m0 = self.mix(k0, k1, 0.5);
                let m1 = self.mix(k1, k2, 0.5);
                let m2 = self.mix(k2, k0, 0.5);
                if e[0] && e[1] && e[2] {
                    self.put([p0, h0, h2], [k0, m0, m2], dd);
                    self.put([h0, p1, h1], [m0, k1, m1], dd);
                    self.put([h2, h1, p2], [m2, m1, k2], dd);
                    self.put([h0, h1, h2], [m0, m1, m2], dd);
                } else if e[0] && e[1] {
                    self.put([h0, p1, h1], [m0, k1, m1], dd);
                    self.put([p0, h0, h1], [k0, m0, m1], dd);
                    self.put([p0, h1, p2], [k0, m1, k2], dd);
                } else if e[1] && e[2] {
                    self.put([h1, p2, h2], [m1, k2, m2], dd);
                    self.put([p1, h1, h2], [k1, m1, m2], dd);
                    self.put([p1, h2, p0], [k1, m2, k0], dd);
                } else if e[2] && e[0] {
                    self.put([h2, p0, h0], [m2, k0, m0], dd);
                    self.put([p2, h2, h0], [k2, m2, m0], dd);
                    self.put([p2, h0, p1], [k2, m0, k1], dd);
                } else if e[0] {
                    self.put([p0, h0, p2], [k0, m0, k2], dd);
                    self.put([h0, p1, p2], [m0, k1, k2], dd);
                } else if e[1] {
                    self.put([p1, h1, p0], [k1, m1, k0], dd);
                    self.put([h1, p2, p0], [m1, k2, k0], dd);
                } else {
                    self.put([p2, h2, p1], [k2, m2, k1], dd);
                    self.put([h2, p0, p1], [m2, k0, k1], dd);
                }
                return;
            }
        }
        if !behind {
            let c = [self.attr[k[0]], self.attr[k[1]], self.attr[k[2]]];
            self.emit([s[0][0], s[0][1], q[0][2] * (1.0 - d[0])], [s[1][0], s[1][1], q[1][2] * (1.0 - d[1])], [s[2][0], s[2][1], q[2][2] * (1.0 - d[2])], c, 1.0);
            return;
        }
        let mut j = 1;
        while j + 1 < cut.len() {
            let c = [self.attr[cut_attr[0]], self.attr[cut_attr[j]], self.attr[cut_attr[j + 1]]];
            self.emit(cut[0], cut[j], cut[j + 1], c, 1.0);
            j += 1;
        }
    }

    /// One triangle as it lies in the picture (x and y there, z how far ahead), written for the card.
    fn emit(&mut self, mut a: [f64; 3], mut b: [f64; 3], mut c: [f64; 3], colours: [Rgb; 3], shade: f64) {
        let (z0, z1, z2) = (a[2], b[2], c[2]);
        let range = self.range;
        // How near the nearest thing of any size is, past the eye's own few metres: the next frame's depth goes by it.
        let least = z0.min(z1).min(z2);
        if self.counts && least < self.nearest && (z0 > SPLIT || z1 > SPLIT || z2 > SPLIT) && ((b[0] - a[0]) * (c[1] - a[1]) - (c[0] - a[0]) * (b[1] - a[1])).abs() > SIZED {
            self.nearest = if least > SPLIT { least } else { SPLIT };
        }
        // A thing thinner than a pixel is widened across its length to `thin.least` of the picture's pixels.
        if let Some(thin) = self.thin {
            let (mx, my) = ((a[0] + b[0] + c[0]) / 3.0, (a[1] + b[1] + c[1]) / 3.0);
            let middle = thin.fovea > 0.0 && (mx - thin.cx).abs() < thin.fovea && (my - thin.cy).abs() < thin.fovea;
            let (px, py) = if middle { (thin.mx, thin.my) } else { (thin.fx, thin.fy) };
            let least = thin.least;
            let (x0, y0, x1, y1, x2, y2) = ((a[0] - mx) / px, (a[1] - my) / py, (b[0] - mx) / px, (b[1] - my) / py, (c[0] - mx) / px, (c[1] - my) / py);
            let e01 = (x1 - x0).powi(2) + (y1 - y0).powi(2);
            let e12 = (x2 - x1).powi(2) + (y2 - y1).powi(2);
            let e20 = (x0 - x2).powi(2) + (y0 - y2).powi(2);
            let long = if e01 > e12 { if e01 > e20 { e01 } else { e20 } } else if e12 > e20 { e12 } else { e20 };
            let twice = ((x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0)).abs();
            let mut facing = false;
            if long > least * least && twice * twice < least * least * long && twice > 1e-9 * long {
                let wide = if self.card { if self.stretch != 0.0 { self.stretch } else { 1.0 } } else { 1.0 };
                let (kx, ky) = (1.0 / (self.sx * wide), 1.0 / (self.sy * wide));
                let (xx0, yy0, xx1, yy1, xx2, yy2) = (a[0] * kx * z0, a[1] * ky * z0, b[0] * kx * z1, b[1] * ky * z1, c[0] * kx * z2, c[1] * ky * z2);
                let (ux, uy, uz, vx, vy, vz) = (xx1 - xx0, yy1 - yy0, z1 - z0, xx2 - xx0, yy2 - yy0, z2 - z0);
                let (nx, ny, nz) = (uy * vz - uz * vy, uz * vx - ux * vz, ux * vy - uy * vx);
                let (sx, sy, sz) = (xx0 + xx1 + xx2, yy0 + yy1 + yy2, z0 + z1 + z2);
                let along = nx * sx + ny * sy + nz * sz;
                facing = along * along > thin.facing * thin.facing * (nx * nx + ny * ny + nz * nz) * (sx * sx + sy * sy + sz * sz);
            }
            if facing {
                let length = long.sqrt();
                let (ex, ey) = if long == e01 { ((x1 - x0) / length, (y1 - y0) / length) } else if long == e12 { ((x2 - x1) / length, (y2 - y1) / length) } else { ((x0 - x2) / length, (y0 - y2) / length) };
                let grow = (least * length) / twice - 1.0;
                let (d0, d1, d2) = ((y0 * ex - x0 * ey) * grow, (y1 * ex - x1 * ey) * grow, (y2 * ex - x2 * ey) * grow);
                a[0] -= ey * d0 * px;
                a[1] += ex * d0 * py;
                b[0] -= ey * d1 * px;
                b[1] += ex * d1 * py;
                c[0] -= ey * d2 * px;
                c[1] += ex * d2 * py;
            }
        }
        // Depth (planet.mjs depthAt): all one part, or the eye's own few metres and then the far.
        let depth = |z: f64| {
            if range.split == f64::INFINITY {
                range.a - range.b / z
            } else if z <= range.split {
                range.a - range.b / z
            } else if z >= range.open {
                range.c - range.d / z
            } else {
                SHARE
            }
        };
        for (p, z, colour) in [(a, z0, colours[0]), (b, z1, colours[1]), (c, z2, colours[2])] {
            self.vertices.extend_from_slice(&[p[0] as f32, p[1] as f32, depth(z) as f32, (colour[0] as f64 * shade) as f32, (colour[1] as f64 * shade) as f32, (colour[2] as f64 * shade) as f32]);
            // Every shape says how far off its corners are: 1/z, which the card writes beside the screens' mask for the lens.
            self.uvs.extend_from_slice(&[0.0, 0.0, (1.0 / z.max(1e-4)) as f32, -1.0]);
        }
    }
}
