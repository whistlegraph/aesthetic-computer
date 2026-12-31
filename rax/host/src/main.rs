//! raxhost: a rax film recording (`.raxrec`) drawn again natively, to video.
//!
//!   raxhost <take.raxrec> --out film.mp4 [--size 1080x1920] [--fps 60] [--frames a..b]
//!
//! See ../README.md for what matches the production client and what does not.
mod gpu;
mod planet;
mod project;
mod sky;
mod take;

use project::{Projector, Thin, SKY_SCALE};
use std::io::Write;
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

const USAGE: &str = "usage: raxhost <take.raxrec> --out film.mp4 [--size WxH] [--fps 60] [--frames a..b]
  --out PATH         an .mp4, or an image pattern such as frames/f%05d.png (numbered by the recorded frame)
  --size WxH         the picture's size (default: meta.json's size, else 1080x1920); the recorded vertical field of view is kept
  --fps N            the video's frame rate (default 60); every recorded frame is one video frame
  --by-time          instead, sample the recorded clock once per video frame (a take recorded at a display's own rate)
  --frames a..b      recorded frames a to b, both included (default: all)
  --fovea F          the share of the wide picture drawn sharp, 0 for none (default 0.5, as view.mjs)
  --aa N             supersampling each way, 1 to 3 (default 1, as view.mjs)
  --fine N           picture pixels to a grid pixel, 1 or 2 (default 2: a display of two device pixels)
  --plain            no grade, grain or colour split (glaze 0, grain 0, chroma 0)
  --no-overlay       leave out the film's fade and flash
  --crf N / --preset P   x264's quality and speed (default 16, veryfast)
  --water Y          the height of the room's water (not in a recording): the lens's underwater look when the eye is below it
  --pool X0,X1,Z0,Z1 with --water: the lens's own water surface between these bounds (the WebGPU host's dive room; see README)
  --dump FILE        write the last frame's triangles as laid out (18 floats each), for tools/check-projector.mjs
  --try-planet R     lay the land round a ball of radius R whatever the take says (a test of the bend)";

fn die(text: &str) -> ! {
    eprintln!("{text}");
    std::process::exit(2);
}

struct Args {
    take: PathBuf,
    out: String,
    size: Option<(u32, u32)>,
    fps: f64,
    by_time: bool,
    frames: Option<(u64, u64)>,
    fovea: f32,
    aa: u32,
    fine: u32,
    plain: bool,
    overlay: bool,
    crf: String,
    preset: String,
    water: Option<f64>,
    pool: Option<[f32; 4]>,
    dump: Option<String>,
    try_planet: Option<f64>,
}

fn args() -> Args {
    let mut a = Args { take: PathBuf::new(), out: String::new(), size: None, fps: 60.0, by_time: false, frames: None, fovea: 0.5, aa: 1, fine: 2, plain: false, overlay: true, crf: "16".into(), preset: "veryfast".into(), water: None, pool: None, dump: None, try_planet: None };
    let mut given = std::env::args().skip(1);
    let mut take = None;
    while let Some(arg) = given.next() {
        let mut value = |name: &str| given.next().unwrap_or_else(|| die(&format!("{name} needs a value\n{USAGE}")));
        match arg.as_str() {
            "--out" => a.out = value("--out"),
            "--size" => {
                let v = value("--size");
                let (w, h) = v.split_once('x').unwrap_or_else(|| die("--size is WxH, such as 1080x1920"));
                let (w, h): (u32, u32) = (w.parse().unwrap_or(0), h.parse().unwrap_or(0));
                if w == 0 || h == 0 || w % 2 == 1 || h % 2 == 1 || w > 8192 || h > 8192 {
                    die("--size needs two even numbers up to 8192");
                }
                a.size = Some((w, h));
            }
            "--fps" => a.fps = value("--fps").parse().ok().filter(|f| *f > 0.0 && *f <= 240.0).unwrap_or_else(|| die("--fps is a number up to 240")),
            "--by-time" => a.by_time = true,
            "--frames" => {
                let v = value("--frames");
                let (from, to) = v.split_once("..").unwrap_or((&v, &v));
                let from = from.parse().unwrap_or_else(|_| die("--frames is a..b, such as 0..119"));
                let to = if to.is_empty() { u64::MAX } else { to.parse().unwrap_or_else(|_| die("--frames is a..b, such as 0..119")) };
                a.frames = Some((from, to));
            }
            "--fovea" => a.fovea = value("--fovea").parse().ok().filter(|f| *f >= 0.0 && *f <= 0.9).unwrap_or_else(|| die("--fovea is 0 to 0.9")),
            "--aa" => a.aa = value("--aa").parse().ok().filter(|n| (1..=3).contains(n)).unwrap_or_else(|| die("--aa is 1, 2 or 3")),
            "--fine" => a.fine = value("--fine").parse().ok().filter(|n| (1..=2).contains(n)).unwrap_or_else(|| die("--fine is 1 or 2")),
            "--plain" => a.plain = true,
            "--no-overlay" => a.overlay = false,
            "--crf" => a.crf = value("--crf"),
            "--preset" => a.preset = value("--preset"),
            "--water" => a.water = Some(value("--water").parse().unwrap_or_else(|_| die("--water is the water's height, such as -40"))),
            "--pool" => {
                let v: Vec<f32> = value("--pool").split(',').filter_map(|n| n.parse().ok()).collect();
                a.pool = Some(v.try_into().unwrap_or_else(|_| die("--pool is x0,x1,z0,z1, such as -8,8,-4,24")));
            }
            "--dump" => a.dump = Some(value("--dump")),
            "--try-planet" => a.try_planet = value("--try-planet").parse().ok(),
            "-h" | "--help" => {
                println!("{USAGE}");
                std::process::exit(0);
            }
            other if other.starts_with("--") => die(&format!("unknown option {other}\n{USAGE}")),
            other => take = Some(PathBuf::from(other)),
        }
    }
    a.take = take.unwrap_or_else(|| die(USAGE));
    if a.out.is_empty() {
        die(USAGE);
    }
    a
}

fn main() {
    let args = args();
    let started = Instant::now();
    let (take, mut meshes) = take::Take::open(&args.take).unwrap_or_else(|e| die(&e));
    if take.frames.is_empty() {
        die("the take has no frames");
    }
    let (width, height) = args.size.or(take.size).unwrap_or((1080, 1920));
    // Which recorded frame each video frame shows.
    let (from, to) = args.frames.unwrap_or((0, u64::MAX));
    let first = take.frames.iter().position(|f| f.n >= from).unwrap_or_else(|| die("--frames starts past the take's end"));
    let last = take.frames.iter().rposition(|f| f.n <= to).filter(|l| *l >= first).unwrap_or_else(|| die("--frames holds no frame of the take"));
    let picks: Vec<usize> = if args.by_time {
        // (export/webgpu.mjs: the last recorded pose at or before each video frame's time.)
        let (t0, t1) = (take.frames[first].t, take.frames[last].t);
        let count = ((t1 - t0) / 1000.0 * args.fps).floor() as usize + 1;
        let mut cursor = first;
        (0..count)
            .map(|i| {
                let t = t0 + i as f64 / args.fps * 1000.0;
                while cursor < last && take.frames[cursor + 1].t <= t {
                    cursor += 1;
                }
                cursor
            })
            .collect()
    } else {
        (first..=last).collect()
    };
    let mut card = gpu::Card::new(gpu::Options {
        width,
        height,
        fovea: args.fovea,
        aa: args.aa,
        fine: args.fine,
        // (view.mjs: the glaze is on; GRAIN 0.04; CHROMA 1.1; the air is all there.)
        glaze: if args.plain { 0.0 } else { 1.0 },
        grain: if args.plain { 0.0 } else { 0.04 },
        chroma: if args.plain { 0.0 } else { 1.1 },
        mist: 1.0,
    })
    .unwrap_or_else(|e| die(&e));
    eprintln!("raxhost: {} | {}x{} | {} frames at {} fps | take read in {:.1} s", card.adapter, width, height, picks.len(), args.fps, started.elapsed().as_secs_f64());
    // The encoder: raw frames down a pipe to ffmpeg.
    let stills = args.out.contains('%');
    let mut ffmpeg = Command::new("ffmpeg");
    ffmpeg.args(["-v", "error", "-y", "-f", "rawvideo", "-pix_fmt", "rgba", "-s", &format!("{width}x{height}"), "-r", &args.fps.to_string(), "-i", "-"]);
    if stills {
        ffmpeg.args(["-start_number", &take.frames[first].n.to_string(), &args.out]);
    } else {
        ffmpeg.args(["-c:v", "libx264", "-preset", &args.preset, "-crf", &args.crf, "-pix_fmt", "yuv420p", "-movflags", "+faststart", &args.out]);
    }
    let mut ffmpeg = ffmpeg.stdin(Stdio::piped()).spawn().unwrap_or_else(|e| die(&format!("ffmpeg could not be started: {e}")));
    let mut pipe = ffmpeg.stdin.take().unwrap();

    let mut p = Projector::new();
    // (view.mjs: `fine` is 0.16 while the picture is not full; `thin` from the sizes the card draws the world at.)
    p.fine = 0.16;
    let (far, middle) = card.world_pixels();
    let fovea = args.fovea as f64;
    p.thin = Some(Thin { least: 1.2, facing: 0.45, fx: 2.0 / far.0 as f64, fy: 2.0 / far.1 as f64, fovea, mx: 2.0 * fovea / middle.0 as f64, my: 2.0 * fovea / middle.1 as f64, cx: 0.0, cy: 0.0 });
    let mut dome: Option<(u32, [Vec<f32>; 4])> = None;
    let mut pixels = Vec::new();
    let (mut projecting, mut drawing, mut encoding) = (Duration::ZERO, Duration::ZERO, Duration::ZERO);
    let mut triangles = 0usize;
    let rolled = Instant::now();
    // (The depth's share goes by how near things were the frame before: so the frame before the first is laid out too, undrawn.)
    let mut shown: Option<usize> = None;
    let warm = if first > 0 { Some(first - 1) } else { None };
    for (i, pick) in warm.into_iter().map(|w| (usize::MAX, w)).chain(picks.iter().copied().enumerate()) {
        let at = Instant::now();
        let f = &take.frames[pick];
        if shown != Some(pick) {
            let aspect = width as f64 / height as f64;
            let recorded = f.sy / f.sx;
            p.eye = f.eye;
            p.forward = f.forward;
            p.up = f.up;
            let (fw, u) = (f.forward, f.up);
            p.right = [fw[1] * u[2] - fw[2] * u[1], fw[2] * u[0] - fw[0] * u[2], fw[0] * u[1] - fw[1] * u[0]];
            p.sy = f.sy;
            // (Another shape of picture keeps the recorded vertical field of view: export/webgpu.mjs.)
            p.sx = if (recorded - aspect).abs() < 1e-6 { f.sx } else { f.sy / aspect };
            p.lens = f.lens;
            p.card = true;
            p.stretch = planet::lens_wide(p.sx, p.sy, p.lens);
            p.planet = args.try_planet.unwrap_or(f.planet);
            p.ground = f.ground;
            p.frame();
            // The sky's dome, about the eye and not wrapped round the planet, each layer at its own far depth (view.mjs).
            let step = sky::step_of(f.sky_phase);
            if dome.as_ref().map(|d| d.0) != Some(step) {
                dome = Some((step, sky::sky_dome(step)));
            }
            p.bends = false;
            p.counts = false;
            for (index, layer) in dome.as_ref().unwrap().1.iter().enumerate() {
                let from = p.triangle_count();
                p.draw(layer, [f.eye[0], f.eye[1], f.eye[2], 0.0, 0.0, SKY_SCALE, 0.0]);
                let depth = (1.0 - (index as f64 + 1.0) / 4194304.0) as f32;
                for k in (from * 18 + 2..p.vertices.len()).step_by(6) {
                    p.vertices[k] = depth;
                }
            }
            p.bends = true;
            p.counts = true;
            for d in &f.draws {
                let mesh = meshes.mesh(d.id).unwrap_or_else(|e| die(&e));
                p.draw(mesh, d.pose);
            }
            shown = Some(pick);
        }
        projecting += at.elapsed();
        if i == usize::MAX {
            continue;
        }
        let at = Instant::now();
        let today = sky::sky_at(sky::step_of(f.sky_phase) as f64 / sky::STEPS);
        let aperture = f.aperture.filter(|a| *a > 0.0);
        let focal = f.focal_length.filter(|l| *l > 0.0).unwrap_or(30.0);
        let look = gpu::Look {
            sx: p.sx as f32,
            sy: p.sy as f32,
            wide: p.stretch as f32,
            lens: p.lens as f32,
            time: ((f.t / 1000.0) % 1000.0) as f32,
            clear: sky::rgb(today.horizon),
            // (view.mjs lensNow, with a film's camera: focus is its focusDistance; dof and bokeh only with an aperture.)
            focus: f.focus_distance.filter(|d| *d > 0.0).map_or(0.0, |d| (1.0 / d) as f32),
            dof: aperture.map_or(0.0, |a| ((2.8 / a) * focal / 30.0).min(6.0) as f32),
            bokeh: aperture.map_or(0.0, |a| ((focal * focal) / (1000.0 * a) / 24.0 / 2.0) as f32),
            // (dive.mjs `immersion`: the lens crosses the meniscus over the first 35 cm.)
            water: args.water.map_or(0.0, |level| ((level - f.eye[1]) / 0.35).clamp(0.0, 1.0) as f32),
            pool: args.water.zip(args.pool).map(|(level, bounds)| {
                let v = |a: [f64; 3]| [a[0] as f32, a[1] as f32, a[2] as f32, 0.0];
                [[f.eye[0] as f32, (f.eye[1] - level) as f32, f.eye[2] as f32, 1.0], v(p.right), v(p.up), v(p.forward), bounds]
            }),
        };
        card.present(&p.vertices, &p.uvs, &look, &mut pixels);
        triangles += p.triangle_count();
        // 🎬 The film's fade to black and the white of a hit (film/overlay.mjs paintOverlay: the flash, then the fade over it).
        if args.overlay && (f.fade > 0.0 || f.flash > 0.0) {
            let (flash, fade) = (f.flash.clamp(0.0, 1.0) as f32, f.fade.clamp(0.0, 1.0) as f32);
            for px in pixels.chunks_exact_mut(4) {
                for c in &mut px[..3] {
                    let v = *c as f32 + (255.0 - *c as f32) * flash;
                    *c = (v * (1.0 - fade) + 0.5) as u8;
                }
            }
        }
        drawing += at.elapsed();
        let at = Instant::now();
        if pipe.write_all(&pixels).is_err() {
            die("ffmpeg stopped taking frames");
        }
        encoding += at.elapsed();
        if (i + 1) % 100 == 0 {
            eprintln!("raxhost: frame {} of {} ({:.3} s a frame)", i + 1, picks.len(), rolled.elapsed().as_secs_f64() / (i + 1) as f64);
        }
    }
    drop(pipe);
    if let Some(path) = &args.dump {
        std::fs::write(path, bytemuck::cast_slice::<f32, u8>(&p.vertices)).unwrap_or_else(|e| die(&format!("{path}: {e}")));
    }
    let status = ffmpeg.wait().unwrap_or_else(|e| die(&format!("ffmpeg: {e}")));
    if !status.success() {
        die("ffmpeg failed");
    }
    let n = picks.len() as f64;
    let total = rolled.elapsed().as_secs_f64();
    eprintln!(
        "raxhost: {} frames in {:.1} s: {:.4} s a frame ({:.1} a second) | laying out {:.4} | drawing and reading back {:.4} | handing to ffmpeg {:.4} | {:.0} triangles a frame",
        picks.len(), total, total / n, n / total, projecting.as_secs_f64() / n, drawing.as_secs_f64() / n, encoding.as_secs_f64() / n, triangles as f64 / n
    );
    println!("{}", args.out);
}
