// Trackdrum, 2026.12.09
// The AC watch's drum head, played out loud here.

/* 📝 Notes
  The AC watch app is Menu Band's TrackDrum: the whole watch face is one
  drum head. It posts every strike, lift and rub to the session server
  (POST /trackdrum), which hands them to every open trackdrum piece over UDP,
  with the socket as a fallback; whichever copy lands first plays and the
  other is dropped. Everyone on /trackdrum hears every watch: one drum circle.

  Each strike arrives as where it landed on the head (depth `r` from the
  centre 0..1, angle `t`), how hard (`v`, 0..127), the fingers resting on the
  head (`a`, as [r, t]) and the crown's tuning (`u`, semitones). It is played
  with the same layers AC OS's notepat plays for Menu Band's TrackDrum
  (fedac/native/pieces/notepat.mjs): ten Bessel modes of a circular membrane
  damped by the resting fingers, a kick at the centre, tom, snare and hat
  rings, a click at the rim. Tapping this screen strikes it here too.
*/

const { abs, cos, sin, atan2, hypot, min, max, pow, round, PI } = Math;

// Mode number, Bessel root and strike weight for the first ten modes.
const MODES = [
  { m: 0, root: 2.4048, gain: 0.46 }, { m: 1, root: 3.8317, gain: 0.70 },
  { m: 2, root: 5.1356, gain: 0.58 }, { m: 0, root: 5.5201, gain: 0.34 },
  { m: 3, root: 6.3802, gain: 0.40 }, { m: 1, root: 7.0156, gain: 0.34 },
  { m: 4, root: 7.5883, gain: 0.29 }, { m: 2, root: 8.4172, gain: 0.24 },
  { m: 0, root: 8.6537, gain: 0.15 }, { m: 5, root: 8.7715, gain: 0.18 },
];
const HAT_FREQS = [800, 540, 522.7, 369.6]; // the 808 hat cluster at the edge

// The five rings from the centre out: where each starts, its skin (Menu
// Band's light membrane) and the colour a strike flashes.
const ZONES = [
  { name: "kick", inner: 0, outer: 0.30, skin: [122, 74, 48], flash: [210, 60, 60] },
  { name: "tom", inner: 0.30, outer: 0.46, skin: [214, 173, 102], flash: [225, 130, 55] },
  { name: "snare", inner: 0.46, outer: 0.64, skin: [194, 115, 77], flash: [235, 220, 170] },
  { name: "hat", inner: 0.64, outer: 0.88, skin: [184, 196, 158], flash: [110, 215, 225] },
  { name: "rim", inner: 0.88, outer: 1, skin: [247, 232, 196], flash: [180, 140, 235] },
];
const FLASH_FRAMES = 30; // half a second at 60 fps

let udpChannel, server;
let listeningUdp = false, listeningSocket = false;
const seen = new Set(), seenOrder = []; // `${sender}:${count}`, so a UDP+socket pair plays once
let strikes = []; // { r, t, zone, v, frame }
let frame = 0;
let hits = 0, lastHitFrame = -Infinity;
const watches = new Set();
let rubNoise, rubTone; // the held voices while a watch rubs the head
let local = null; // a pointer striking this screen: { r, t }

function boot({ net: { socket, udp } }) {
  udpChannel = udp((type, content) => {
    if (type === "trackdrum") receive(content);
  });
  server = socket((id, type, content) => {
    if (type.startsWith("connected")) {
      server.send("trackdrum:listen", true);
      listeningSocket = true;
    }
    if (type === "trackdrum") receive(content);
  });
}

function sim({ sound }) {
  frame += 1;
  // UDP connects on its own time and again after every drop: ask to listen
  // each time it comes up.
  if (udpChannel?.connected && !listeningUdp) {
    udpChannel.send("trackdrum:listen", true);
    listeningUdp = true;
  } else if (!udpChannel?.connected) listeningUdp = false;
  for (const event of inbox.splice(0)) play(sound, event);
  strikes = strikes.filter((s) => frame - s.frame < FLASH_FRAMES);
}

// Events land from the network between frames; they play on the next sim.
const inbox = [];
function receive(content) {
  const data = typeof content === "string" ? safeParse(content) : content;
  for (const event of data?.events || []) {
    const key = `${event.w}:${event.i}`;
    if (seen.has(key)) continue;
    seen.add(key);
    seenOrder.push(key);
    if (seenOrder.length > 512) seen.delete(seenOrder.shift());
    if (event.w) watches.add(event.w);
    inbox.push(event);
  }
}

function safeParse(text) {
  try { return JSON.parse(text); } catch { return null; }
}

function play(sound, e) {
  if (e.k === "s") strike(sound, e.r, e.t, e.v, e.a || [], e.u || 0);
  else if (e.k === "l") liftOff(sound, e.r, e.t, e.n || 0, e.p || 0, e.u || 0);
  else if (e.k === "r") rub(sound, e);
  else if (e.k === "x") stillRub();
}

function smoothstep(edge0, edge1, x) {
  const t = min(1, max(0, (x - edge0) / (edge1 - edge0)));
  return t * t * (3 - 2 * t);
}

// Bessel J of integer order by ascending series, built by ratio so no
// factorial is formed. The head only asks for m ≤ 5 and x ≤ 8.8.
function besselJ(m, x) {
  const h = x / 2;
  let term = 1;
  for (let i = 1; i <= m; i++) term *= h / i;
  let sum = term;
  for (let k = 1; k < 24; k++) {
    term *= (-h * h) / (k * (k + m));
    sum += term;
    if (abs(term) < 1e-9) break;
  }
  return sum;
}

function zoneOf(r) {
  return ZONES.find((z) => r < z.outer) || ZONES[ZONES.length - 1];
}

// A strike (notepat.mjs playPadStrike), from where it landed rather than a
// pad position: depth r, angle t, velocity 0..127, resting fingers as [r, t].
function strike(sound, radius, theta, velocity, anchors, tune) {
  if (!sound?.synth) return;
  const v = min(2.2, max(0.1, velocity / 100));
  const pan = min(1, max(-1, cos(theta) * radius * 0.72));
  const strikeLevel = v * (1 - 0.38 * smoothstep(0.46, 1, radius));
  const edge = smoothstep(0.62, 0.70, radius);
  const outerClick = smoothstep(0.88, 0.965, radius);
  const hatEdge = edge * (1 - outerClick * 0.94);
  const tomBand = smoothstep(0.23, 0.31, radius) * (1 - smoothstep(0.40, 0.48, radius));
  const snareBand = smoothstep(0.40, 0.48, radius) * (1 - smoothstep(0.62, 0.70, radius));
  const tension = (1 + min(0.45, anchors.length * 0.10)) * pow(2, tune / 12);
  const fingerDamping = min(0.68, anchors.length * 0.13);
  const fundamental = (104 + radius * 28) * tension;
  const hit = (type, tone, duration, volume, attack, decay) => {
    if (!(volume > 0.001) || !(tone > 0)) return;
    sound.synth({ type, tone, duration, volume, attack, decay, pan });
  };

  const centerKick = 1 - smoothstep(0.10, 0.38, radius);
  if (centerKick > 0.01) {
    const k = centerKick * strikeLevel;
    hit("noise", 2500, 0.0025, 0.48 * k, 0.0002, 0.0022);
    hit("sine", 200, 0.012, 0.90 * k, 0.0005, 0.011);
    hit("sine", 150, 0.045, 1.05 * k, 0.001, 0.044);
    hit("sine", 90, 0.080, 0.70 * k, 0.002, 0.078);
    hit("sine", 55, 0.17, 0.74 * k, 0.003, 0.164);
  }

  const membraneBlend = 0.12 + 0.88 * smoothstep(0.12, 0.40, radius);
  MODES.forEach((mode, i) => {
    const shape = abs(besselJ(mode.m, mode.root * radius) * cos(mode.m * theta));
    // A mode shaped strongly where a finger rests barely sounds.
    let constraint = 1;
    for (const [ar, at] of anchors) {
      const pinned = abs(besselJ(mode.m, mode.root * ar) * cos(mode.m * at));
      constraint *= max(0.18, 1 - pinned * 0.72);
    }
    const amplitude = mode.gain * shape * constraint * (1 - edge) * strikeLevel * membraneBlend;
    if (!(amplitude > 0.004)) return;
    const duration = max(0.060, (0.285 - i * 0.019) * (1 - fingerDamping));
    hit("sine", fundamental * (mode.root / MODES[0].root), duration, amplitude * 0.82, 0.0008, duration * 0.94);
  });

  const contact = 0.012 + hatEdge * 0.014;
  hit("noise", 2400 + hatEdge * 6200, contact,
    (0.22 + hatEdge * 0.09) * (1 - outerClick * 0.58) * strikeLevel, 0.0002, contact * 0.92);
  if (tomBand > 0.01) {
    hit("sine", 148 * tension, 0.105, 0.25 * tomBand * strikeLevel, 0.0005, 0.098);
    hit("triangle", 222 * tension, 0.052, 0.12 * tomBand * strikeLevel, 0.0003, 0.048);
  }
  if (snareBand > 0.01) {
    hit("noise", 4300, 0.064, 0.24 * snareBand * strikeLevel, 0.0003, 0.060);
    hit("square", 196 * tension, 0.038, 0.045 * snareBand * strikeLevel, 0.0004, 0.035);
  }
  if (hatEdge > 0.02) {
    for (const f of HAT_FREQS) {
      hit("square", f, 0.008 + hatEdge * 0.014, 0.035 * hatEdge * strikeLevel, 0.0002, 0.007 + hatEdge * 0.012);
    }
  }
  if (outerClick > 0.01) {
    const click = outerClick * v;
    hit("noise", 7200, 0.0020, 0.50 * click, 0.00005, 0.00165);
    hit("triangle", 1650 * tension, 0.0040, 0.38 * click, 0.00008, 0.0035);
    hit("sine", 520 * tension, 0.0055, 0.20 * click, 0.0001, 0.0048);
  }

  strikes.push({ r: radius, t: theta, zone: zoneOf(radius), v, frame });
  if (strikes.length > 16) strikes.shift();
  hits += 1;
  lastHitFrame = frame;
}

// A finger leaving the head (notepat.mjs playPadLift): `anchors` fingers
// still down, `proximity` how close they sit (0..1).
function liftOff(sound, distance, theta, anchors, proximity, tune) {
  if (!sound?.synth) return;
  const v = 64 / 127;
  const pan = min(1, max(-1, cos(theta) * distance * 0.72));
  const tension = (1 + min(0.62, anchors * 0.12 + proximity * 0.26)) * pow(2, tune / 12);
  const damping = max(0.45, 1 - anchors * 0.09 - proximity * 0.22);
  const edge = smoothstep(0.62, 0.70, distance);
  const outerClick = smoothstep(0.88, 0.965, distance);
  const centerKick = 1 - smoothstep(0.10, 0.38, distance);
  const tomBand = smoothstep(0.23, 0.31, distance) * (1 - smoothstep(0.40, 0.48, distance));
  const snareBand = smoothstep(0.40, 0.48, distance) * (1 - smoothstep(0.62, 0.70, distance));
  const hit = (type, tone, duration, volume, attack, decay) => {
    if (!(volume > 0.001)) return;
    sound.synth({ type, tone, duration, volume, attack, decay, pan });
  };
  if (centerKick > 0.01) {
    hit("sine", 70 * tension, 0.045 * damping, 0.18 * centerKick * v, 0.0005, 0.043 * damping);
    hit("noise", 1450, 0.003, 0.07 * centerKick * v, 0.0001, 0.0027);
  }
  if (tomBand > 0.01) hit("sine", 148 * tension, 0.022 * damping, 0.10 * tomBand * v, 0.0002, 0.020 * damping);
  if (snareBand > 0.01) {
    hit("noise", 3500 * tension, 0.006 * damping, 0.12 * snareBand * v, 0.0001, 0.0055 * damping);
    hit("triangle", 190 * tension, 0.016 * damping, 0.065 * snareBand * v, 0.0002, 0.014 * damping);
  }
  const hatLift = edge * (1 - outerClick * 0.92);
  if (hatLift > 0.01) for (const f of HAT_FREQS) hit("square", f, 0.005, 0.014 * hatLift * v, 0.0001, 0.0045);
  if (outerClick > 0.01) {
    hit("noise", 7800, 0.0016, 0.32 * outerClick * v, 0.00004, 0.0013);
    hit("triangle", 1900 * tension, 0.0030, 0.24 * outerClick * v, 0.00005, 0.0025);
    hit("sine", 600 * tension, 0.0040, 0.12 * outerClick * v, 0.00008, 0.0034);
  }
}

// The head rubbed: the watch sends AC OS's friction voice settings (level,
// cutoff, resonance, roughness, release); here a held noise band at the
// cutoff and a sine at the resonance carry it until the finger stops.
function rub(sound, e) {
  if (!sound?.synth) return;
  const noiseVolume = e.l * (1.6 + e.g * 1.4), toneVolume = e.l * (0.5 + e.g * 0.6);
  if (!rubNoise) {
    rubNoise = sound.synth({ type: "noise", tone: e.c, duration: "🔁", volume: noiseVolume, attack: 0.003 });
    rubTone = sound.synth({ type: "sine", tone: e.z, duration: "🔁", volume: toneVolume, attack: 0.003 });
  } else {
    rubNoise.update({ tone: e.c, volume: noiseVolume, duration: 0.03 });
    rubTone.update({ tone: e.z, volume: toneVolume, duration: 0.03 });
  }
}

function stillRub() {
  rubNoise?.kill(0.03);
  rubTone?.kill(0.03);
  rubNoise = rubTone = undefined;
}

function paint({ wipe, ink, circle, write, screen }) {
  wipe(0);
  const cx = screen.width / 2, cy = screen.height / 2 - 6;
  const R = min(screen.width, screen.height - 28) * 0.46;
  for (let z = ZONES.length - 1; z >= 0; z--) {
    const zone = ZONES[z];
    // The struck ring lights in its zone's colour and fades over half a second.
    let lit = 0;
    for (const s of strikes) if (s.zone === zone) lit = max(lit, 1 - (frame - s.frame) / FLASH_FRAMES);
    const c = zone.skin.map((v, i) => round(v + (zone.flash[i] - v) * lit * 0.8));
    ink(...c.map((v) => v * 0.9)).circle(cx, cy, R * zone.outer, true);
    ink(0, 0, 0, 50).circle(cx, cy, R * zone.outer); // the seam
  }
  ink(255, 255, 255, 20).circle(cx, cy, R * 0.15, true); // the dot at the centre

  // A ripple spreads from each strike.
  for (const s of strikes) {
    const age = (frame - s.frame) / FLASH_FRAMES;
    const x = cx + cos(s.t) * s.r * R, y = cy + sin(s.t) * s.r * R;
    ink(...s.zone.flash, round(255 * (1 - age))).circle(x, y, 4 + age * R * 0.4 * min(1.4, s.v));
  }

  const heard = frame - lastHitFrame < 120;
  const status = !listeningUdp && !listeningSocket ? "connecting…"
    : watches.size === 0 ? "listening for a watch"
    : `${watches.size} watch${watches.size > 1 ? "es" : ""} · ${hits} hit${hits === 1 ? "" : "s"}`;
  ink(heard ? [255, 220, 160] : [150, 150, 150]).write(status, { x: 6, y: screen.height - 14 });
}

// Tapping this screen strikes it here (not sent anywhere): a way to hear the
// head without a watch.
function act({ event: e, screen, sound }) {
  const cx = screen.width / 2, cy = screen.height / 2 - 6;
  const R = min(screen.width, screen.height - 28) * 0.46;
  if (e.is("touch")) {
    const r = min(1, hypot(e.x - cx, e.y - cy) / R), t = atan2(e.y - cy, e.x - cx);
    local = { r, t };
    strike(sound, r, t, round(42 + (0.36 + 0.64 * pow(1 - r, 0.62)) * 85), [], 0);
  }
  if (e.is("lift") && local) {
    liftOff(sound, local.r, local.t, 0, 0, 0);
    local = null;
  }
}

function leave() {
  stillRub();
}

export { boot, sim, paint, act, leave };
