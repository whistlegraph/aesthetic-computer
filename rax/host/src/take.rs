//! A `.raxrec` take as rax/export/recorder.mjs and rax/film/shoot.mjs write it:
//! `frames.jsonl` (one JSON object a frame) and `meshes/<id>.bin` (the model's
//! Float32Array as it was handed to Projector.draw: little-endian f32, six a
//! corner (x y z r g b), three corners a triangle, so 72 bytes a triangle).
use serde_json::Value;
use std::collections::HashMap;
use std::fs;
use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};

pub struct Draw {
    pub id: u64,
    /// x, y, z, yaw, pitch, scale, roll (Projector.draw's arguments after the model).
    pub pose: [f64; 7],
}

pub struct Frame {
    pub n: u64,
    pub t: f64,
    pub eye: [f64; 3],
    pub focal_length: Option<f64>,
    pub aperture: Option<f64>,
    pub focus_distance: Option<f64>,
    pub forward: [f64; 3],
    pub up: [f64; 3],
    pub sx: f64,
    pub sy: f64,
    pub lens: f64,
    pub planet: f64,
    pub ground: f64,
    pub sky_phase: f64,
    pub fade: f64,
    pub flash: f64,
    pub draws: Vec<Draw>,
}

fn num(v: &Value) -> Option<f64> {
    v.as_f64()
}
fn vec3(v: &Value) -> Result<[f64; 3], String> {
    let a = v.as_array().ok_or("expected an array of three numbers")?;
    if a.len() != 3 {
        return Err("expected three numbers".into());
    }
    Ok([num(&a[0]).ok_or("nan")?, num(&a[1]).ok_or("nan")?, num(&a[2]).ok_or("nan")?])
}

fn parse(line: &str) -> Result<Frame, String> {
    let v: Value = serde_json::from_str(line).map_err(|e| e.to_string())?;
    let cam = &v["camera"];
    let eye = &cam["eye"];
    let need = |x: &Value, what: &str| num(x).ok_or(format!("frame has no {what}"));
    let mut draws = Vec::new();
    for d in v["draws"].as_array().ok_or("frame has no draws")? {
        let d = d.as_array().ok_or("a draw is not an array")?;
        let id = d.first().and_then(|x| x.as_u64()).ok_or("a draw has no model id")?;
        // (Projector.draw's defaults: 0 for all but the scale, which is 1.)
        let mut pose = [0.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0];
        for (i, slot) in pose.iter_mut().enumerate() {
            if let Some(x) = d.get(i + 1).and_then(num) {
                *slot = x;
            }
        }
        draws.push(Draw { id, pose });
    }
    let overlay = &v["overlay"];
    Ok(Frame {
        n: v["n"].as_u64().ok_or("frame has no n")?,
        t: need(&v["t"], "t")?,
        eye: [need(&eye["x"], "eye.x")?, need(&eye["y"], "eye.y")?, need(&eye["z"], "eye.z")?],
        focal_length: num(&eye["focalLength"]),
        aperture: num(&eye["aperture"]),
        focus_distance: num(&eye["focusDistance"]),
        forward: vec3(&cam["forward"])?,
        up: vec3(&cam["up"])?,
        sx: need(&cam["sx"], "camera.sx")?,
        sy: need(&cam["sy"], "camera.sy")?,
        lens: num(&cam["lens"]).unwrap_or(0.0),
        planet: num(&v["planet"]).unwrap_or(0.0),
        ground: num(&v["ground"]).unwrap_or(0.0),
        sky_phase: need(&v["sky"]["phase"], "sky.phase")?,
        fade: num(&overlay["fade"]).unwrap_or(0.0),
        flash: num(&overlay["flash"]).unwrap_or(0.0),
        draws,
    })
}

pub struct Take {
    pub frames: Vec<Frame>,
    /// meta.json's `size` (the camera page's viewport), when the take has one.
    pub size: Option<(u32, u32)>,
}

/// The take's models, each read once when first drawn.
pub struct Meshes {
    dir: PathBuf,
    meshes: HashMap<u64, Vec<f32>>,
}

impl Take {
    pub fn open(dir: &Path) -> Result<(Take, Meshes), String> {
        let file = fs::File::open(dir.join("frames.jsonl")).map_err(|e| format!("{}: {e}", dir.join("frames.jsonl").display()))?;
        let mut frames = Vec::new();
        for (i, line) in BufReader::new(file).lines().enumerate() {
            let line = line.map_err(|e| e.to_string())?;
            if line.trim().is_empty() {
                continue;
            }
            frames.push(parse(&line).map_err(|e| format!("frames.jsonl line {}: {e}", i + 1))?);
        }
        // (The recorder writes each line after its new meshes finish saving, so lines can land out of order: export/webgpu.mjs sorts too.)
        frames.sort_by_key(|f| f.n);
        let size = fs::read_to_string(dir.join("meta.json")).ok().and_then(|s| serde_json::from_str::<Value>(&s).ok()).and_then(|m| {
            Some((m["size"][0].as_u64()? as u32, m["size"][1].as_u64()? as u32))
        });
        Ok((Take { frames, size }, Meshes { dir: dir.join("meshes"), meshes: HashMap::new() }))
    }
}

impl Meshes {
    /// A model's floats, read once.
    pub fn mesh(&mut self, id: u64) -> Result<&[f32], String> {
        if !self.meshes.contains_key(&id) {
            let path = self.dir.join(format!("{id}.bin"));
            let bytes = fs::read(&path).map_err(|e| format!("{}: {e}", path.display()))?;
            if bytes.len() % 72 != 0 {
                return Err(format!("{}: {} bytes is not a whole number of triangles (72 bytes each)", path.display(), bytes.len()));
            }
            let floats = bytes.chunks_exact(4).map(|b| f32::from_le_bytes([b[0], b[1], b[2], b[3]])).collect();
            self.meshes.insert(id, floats);
        }
        Ok(&self.meshes[&id])
    }
}
