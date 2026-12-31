//! Port of rax/planet.mjs: the sums project.mjs draws by (depth, the lens's
//! inverse, the horizon). Names and constants are the JS module's.

pub const NEAR: f64 = 0.05;
pub const FAR: f64 = 150000.0;
pub const SPLIT: f64 = 3.0;
pub const SHARE: f64 = 0.04;

/// planet.mjs `depthRange`: how depth is shared out between near and far.
#[derive(Clone, Copy, Debug)]
pub struct Range {
    pub split: f64,
    pub open: f64,
    pub a: f64,
    pub b: f64,
    pub c: f64,
    pub d: f64,
}

pub fn depth_range(clear: f64) -> Range {
    let open = (clear / 4.0).min(FAR / 8.0);
    if !(open > SPLIT) {
        return Range { split: f64::INFINITY, open: 0.0, a: FAR / (FAR - NEAR), b: (FAR * NEAR) / (FAR - NEAR), c: 0.0, d: 0.0 };
    }
    let k = SHARE / (1.0 / NEAR - 1.0 / SPLIT);
    let m = (1.0 - SHARE) / (1.0 / open - 1.0 / FAR);
    Range { split: SPLIT, open, a: k / NEAR, b: k, c: SHARE + m / open, d: m }
}

/// planet.mjs `sight`.
pub fn sight(r: f64, eye: f64, top: f64) -> f64 {
    if !(eye > 0.0) {
        return f64::INFINITY;
    }
    r * (r / (r + eye)).acos() + if top > 0.0 { (2.0 * top * r).sqrt() } else { 0.0 }
}

/// planet.mjs `unlens`: the inverse of r = t (1 + (2 / (1 + sqrt(1 + t t)) - 1) lens).
pub fn unlens(r: f64, lens: f64) -> f64 {
    if !(lens > 0.0) || !(r > 0.0) {
        return r;
    }
    let mut t = r;
    for _ in 0..8 {
        let s = (1.0 + t * t).sqrt();
        let k = 1.0 + (2.0 / (1.0 + s) - 1.0) * lens;
        let dk = (-2.0 * t) / (s * (1.0 + s) * (1.0 + s)) * lens;
        t -= (t * k - r) / (k + t * dk);
    }
    t
}

/// planet.mjs `lensWide`: how much wider the flat picture is drawn than the screen's.
pub fn lens_wide(sx: f64, sy: f64, lens: f64) -> f64 {
    if !(lens > 0.0) {
        return 1.0;
    }
    let r = (1.0 / sx).hypot(1.0 / sy);
    r / unlens(r, lens)
}

/// planet.mjs `bend`: a place in the flat world, measured from the eye, where the ball of radius R puts it.
pub fn bend(dx: f64, y: f64, dz: f64, r: f64, eye: f64) -> [f64; 3] {
    let d = dx.hypot(dz);
    let turn = std::f64::consts::PI.min(d / r);
    let out = r + y;
    let along = if d > 1e-6 { (out * turn.sin()) / d } else { out / r };
    [dx * along, out * turn.cos() - r - eye, dz * along]
}

/// planet.mjs `hidden`: is a ball of radius r, its middle d off along the ground and y over it, wholly out of sight?
pub fn hidden(big: f64, eye: f64, d: f64, y: f64, r: f64) -> bool {
    d - r > (std::f64::consts::PI * big).min(sight(big, eye, y + r))
}

/// planet.mjs `widest`: the widest angle from straight ahead still in the picture, under the lens.
pub fn widest(reach: f64, lens: f64) -> f64 {
    let out = |t: f64| t * (1.0 + (2.0 / (1.0 + (1.0 + t * t).sqrt()) - 1.0) * lens);
    if out(1e4) <= reach {
        return std::f64::consts::PI / 2.0;
    }
    let (mut lo, mut hi) = (0.0, 1e4);
    for _ in 0..40 {
        let mid = (lo + hi) / 2.0;
        if out(mid) < reach {
            lo = mid;
        } else {
            hi = mid;
        }
    }
    let _ = lo;
    hi.atan()
}
