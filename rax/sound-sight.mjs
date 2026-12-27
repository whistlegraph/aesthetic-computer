// 👂 Sound sight (2026-12-06, @jeffrey: "when L2 in the drone is pressed can it
// also highlight sound sources / color them and when we are mousing over we can
// intensify them / like headphones on another user for example"). While a drone
// holds its lens (LT, Z, the right button), whatever makes a sound says where
// it is, here: each sound module calls `heard` as it sets its own voice, the
// view traces each voice and outlines its subject, and the one nearest the aim is
// louder in the mix while the rest step back.
// Closed, `heard` returns at its first line and nothing is kept.

// kind → [the trace's colour, its one word, what it is called under the aim]
export const KINDS = {
  phones: [0xff7ad9, 'phones', 'headphones'],
  radio: [0xffc14d, 'radio', 'radio'],
  board: [0x7de0ff, 'board', 'skateboard'],
  drone: [0xa7f070, 'drone', 'drone'],
  enemy: [0xff6b6b, 'enemy', 'enemy'],
  shot: [0xffffff, 'shot', 'gunfire'],
  sound: [0xd0d4e0, '', ''],
};
export const LIFT = 2.2, DUCK = 0.45; // the gain of the one aimed at, and of every other that has a gain to turn
const BRIEF = 700; // ms a one-shot (a round, a clack) stays marked after it sounds

let open = false, hover = null, hoverCan = false, marked = false, who = null;
const sources = new Map(); // id → { id, kind, x, y, z, level, owner, word, can, until }: `until` 0 for what is said again each frame
const buses = new Map(); // id → { node, at }: a gain a voice plays through, for the lift and the duck
const traces = new Map();
const MAX_TRACES = 12, SAMPLES = 32;

// The analyser is a silent side branch. Never disconnect the speaker or
// sample the room mix. A finite effect's panner can be reused after 'end'.
function unplug(trace) {
  if (!trace?.analyser) return;
  try { trace.node.disconnect(trace.analyser); } catch {} // a finished voice may already have unplugged itself
  trace.node = trace.analyser = null;
}
function forget(id) {
  unplug(traces.get(id));
  traces.delete(id);
}
function traceFor(s) {
  let t = traces.get(s.id);
  if (!t) {
    if (traces.size >= MAX_TRACES) return;
    t = { wave: new Float32Array(SAMPLES) };
    traces.set(s.id, t);
  }
  const node = s.kind === 'phones' ? null : buses.get(s.id)?.node || s.node;
  if (node !== t.node) unplug(t);
  if (node && s.end != null && node.context?.currentTime >= s.end) {
    unplug(t);
  } else if (!t.analyser && node?.context?.createAnalyser && t.unavailable !== node) {
    try {
      const analyser = node.context.createAnalyser();
      analyser.fftSize = 512;
      node.connect(analyser);
      Object.assign(t, { node, analyser, data: new Float32Array(analyser.fftSize) });
    } catch { t.unavailable = node; } // e.g. audio context closed during a frame
  }
  return t;
}

function readTrace(s) {
  const t = traceFor(s);
  if (!t) return;
  const { wave, analyser, data } = t;
  if (analyser) {
    analyser.getFloatTimeDomainData(data);
    // Trigger near a rising zero crossing so a held tone stays legible.
    let start = 0, peak = 0;
    for (let i = 1; i < 128; i++) if (data[i-1] <= 0 && data[i] > 0) { start = i; break; }
    for (let i = start; i < start + 384; i++) peak = Math.max(peak, Math.abs(data[i]));
    // Keep the last audible slice of a brief hit during its short afterglow.
    if (peak > .0001 || !s.until || !t.sampled) {
      const scale = 1 / Math.max(.04, peak);
      for (let i = 0; i < SAMPLES; i++) {
        let sample = 0;
        for (let j = start + i * 12; j < start + (i + 1) * 12; j++)
          if (Math.abs(data[j]) > Math.abs(sample)) sample = data[j];
        wave[i] = sample * scale;
      }
    }
    t.sampled = true;
  } else if (!t.sampled || !s.until) {
    // Remote headphones expose only a loudness reading. Draw a one-sided
    // meter history for these and other sources without local audio.
    if (t.sampled) { wave.fill(0); t.sampled = false; }
    wave.copyWithin(0, 1);
    wave[SAMPLES - 1] = s.until ? s.level * Math.min(1, Math.max(0, (s.until - clock()) / BRIEF)) : s.level;
  }
  return t;
}

const finite = p => p && Number.isFinite(p.x) && Number.isFinite(p.y) && Number.isFinite(p.z);
const clock = () => globalThis.performance?.now?.() ?? Date.now();

// Once a frame, before the sounds are set. `on`: the lens is held in a drone.
// `names`: seat → what that body is called. → whether it is open.
export function sightFrame(on, names = null, now = clock()) {
  on = !!on;
  if (!on && !open) return false;
  who = on ? names : null;
  if (!on || !marked) for (const id of traces.keys()) forget(id);
  if (!on) { open = marked = false; hover = null; hoverCan = false; sources.clear(); level(); return false; }
  open = true;
  for (const [id, s] of sources) if (!(s.until > now)) sources.delete(id); // (what lasts is said again this frame)
  if (!marked) { hover = null; hoverCan = false; } // (no picture drew the marks last frame: nothing is aimed at)
  marked = false;
  level();
  return true;
}
export const sightOpen = () => open;

// A sound, from the module that makes it. `id` null: a one-shot, known by where
// it is (two at one spot are one mark, and the first to name its kind names it).
// `owner`: a seat, or a name. `can`: its gain can be turned (it has a bus, or is a held tone).
export function heard(id, kind, place, loud = 1, { owner = null, word = '', can = false, now = clock(), node, end } = {}) {
  if (!open || !finite(place)) return;
  const brief = id == null;
  if (brief) id = '~' + Math.round(place.x * 2) + ',' + Math.round(place.y * 2) + ',' + Math.round(place.z * 2);
  loud = Number.isFinite(loud) ? Math.max(0, Math.min(1, loud)) : 0;
  let was = sources.get(id);
  if (was) {
    Object.assign(was, { x: place.x, y: place.y, z: place.z, level: Math.max(was.level, loud), can: was.can || can, until: brief ? now + BRIEF : was.until });
    if (word) was.word = word;
    if (was.kind === 'sound') was.kind = kind;
  } else {
    was = { id, kind: KINDS[kind] ? kind : 'sound', x: place.x, y: place.y, z: place.z, level: loud, owner, word, can, until: brief ? now + BRIEF : 0 };
    sources.set(id, was);
  }
  if (node && (was.end == null || end == null || was.end <= end)) {
    was.node = node;
    was.end = end;
    if (brief) traceFor(was); // catch short strikes between pictures
  }
}

// Every body in headphones: nothing of theirs is in this page's mix (their radio is in their ears alone), so it is a mark and a name only.
export function heardBodies(players = [], self = -1) {
  if (!open) return;
  for (let i = 0; i < players.length; i++) {
    const p = players[i];
    if (i !== self && p?.alive && p.phones) heard('phones:' + i, 'phones', p, (p.loud || 0) / 100, { owner: i });
  }
}

export const sightSources = () => [...sources.values()];
export const sightHover = () => hover;

// Only tag the meshes that own the sound. An unowned hit on a wall has a
// waveform of its own and mustn't light up every nearby player.
export function sightSubjects(players = [], bikes = []) {
  const ids = new Set();
  for (const s of sources.values()) {
    ids.add(s.id);
    if (s.kind === 'board') {
      const row = bikes.find(b => 'board:' + b[0] === s.id);
      if (row?.[5] >= 0) ids.add('seat:' + row[5]);
      else if (!row && Number.isInteger(s.owner)) ids.add('seat:' + s.owner);
    } else if (Number.isInteger(s.owner)) ids.add('seat:' + s.owner);
    else if (s.kind === 'shot') {
      let near = -1, distance = 1.1;
      players.forEach((p, i) => {
        if (!p?.alive) return;
        const d = Math.hypot(s.x - p.x, s.y - p.y + .25, s.z - p.z);
        if (d < distance) { near = i; distance = d; }
      });
      if (near >= 0) ids.add('seat:' + near);
    }
  }
  return ids;
}

// What a source is called under the aim: "@handle · headphones".
export function sightName(s) {
  const owner = typeof s.owner === 'number' ? who?.(s.owner) || 'player ' + (s.owner + 1) : s.owner;
  return [owner, s.word || KINDS[s.kind][2]].filter(Boolean).join(": ");
}

// The one nearest the aim, of marks { id, x, y } in screen pixels, within `reach` of it: its id, or null.
export function pickSource(marks, aim = { x: 0, y: 0 }, reach = Infinity) {
  let best = null, least = reach;
  for (const m of marks) {
    const d = Math.hypot(m.x - aim.x, m.y - aim.y);
    if (d <= least) { least = d; best = m.id; }
  }
  return best;
}

// Where each source is on the screen, for the view: `project(x, y, z)` → { x, y } in -1..1 (or null behind the eye),
// W × H the picture, `unit` a HUD pixel, `aim` the reticle or the pointer in pixels from the middle (y up),
// `taken` the HUD's own boxes (from the top left), which no mark is drawn over. The aimed-at one is `hot`, and is kept as the hover.
export function sightMarks(project, W, H, unit = 1, aim = { x: 0, y: 0 }, taken = []) {
  const marks = [];
  for (const s of sources.values()) {
    const at = project(s.x, s.y, s.z);
    if (!at || Math.abs(at.x) > 1 || Math.abs(at.y) > 1) continue;
    // (Not rounded to the HUD's pixels: a mark goes where its source is, smoothly, as the lens zooms and turns.)
    const x = at.x * W / 2, y = at.y * H / 2, px = W / 2 + x, py = H / 2 - y;
    if (taken.some(r => r.w && r.h && px >= r.x && py >= r.y && px < r.x + r.w && py < r.y + r.h)) continue;
    const [ink, tag] = KINDS[s.kind];
    const depth = { phones: 1.75, drone: .2, enemy: .55 }[s.kind];
    const foot = depth && project(s.x, s.y - depth, s.z);
    const below = foot ? Math.max(9 * unit, (at.y - foot.y) * H/2 + 4*unit) : 9 * unit;
    marks.push({ id: s.id, x, y, below, r: (3 + 6 * s.level) * unit, ink, tag, level: s.level, can: s.can, name: '', hot: false });
  }
  hover = pickSource(marks, aim, Math.max(24 * unit, Math.min(W, H) * .14));
  const hot = marks.find(m => m.id === hover);
  if (hot) { hot.hot = true; hot.name = sightName(sources.get(hot.id)); }
  hoverCan = !!hot?.can; marked = true;
  if (marks.length > MAX_TRACES) {
    const distance = m => Math.hypot(m.x - aim.x, m.y - aim.y);
    marks.sort((a,b) => Number(b.hot) - Number(a.hot) || distance(a) - distance(b));
    marks.length = MAX_TRACES;
  }
  const visible = new Set(marks.map(m => m.id));
  for (const id of traces.keys()) if (!visible.has(id)) forget(id);
  for (const m of marks) {
    const trace = readTrace(sources.get(m.id));
    m.wave = trace.wave;
    m.meter = !trace.sampled;
  }
  return marks;
}

// Pack a trace close to its source after names and controls have settled.
// Rectangles share the HUD pixel grid, so steep transients stay connected.
export function drawSightWaves(marks, W, H, u, rect, reserve) {
  for (const m of marks.sort((a,b) => Number(b.hot) - Number(a.hot))) {
    const { wave, meter, hot, ink } = m;
    const amplitude = Math.round(m.r * (hot ? 1.25 : .87));
    const step = hot ? 1.5 * u : u;
    const w = Math.ceil(step * wave.length) + 4*u, h = (meter ? 1 : 2)*amplitude + 4*u;
    const cx = W/2 + m.x, cy = H/2 - m.y;
    const x = Math.round(Math.max(0, Math.min(W - w, cx - w/2)));
    for (const y of [cy + m.below, cy - 24*u - h, cy + 9*u].map(Math.round)) {
      if (x < 0 || x+w > W || y < 0 || y+h > H || !reserve({ x,y,w,h,meter,hot })) continue;
      const left = x - W/2 + 2*u, base = H/2 - y - h + 2*u + (meter ? 0 : amplitude);
      for (const shadow of [true,false]) {
        let prev = Math.round(wave[0] * amplitude);
        const pad = shadow ? u : 0;
        for (let i=0; i<wave.length; i++) {
          if (meter && i%2 === 0) continue;
          const v = Math.round(wave[i] * amplitude);
          const x0 = Math.round(i*step), x1 = Math.round((i+1)*step);
          const low = meter ? 0 : Math.min(prev,v), high = meter ? v : Math.max(prev,v);
          rect(left + x0 - pad, base + low - pad, shadow ? .000002 : 0,
            x1 - x0 + 2*pad, high - low + u + 2*pad, shadow ? 0x10131c : hot ? 0xffffff : ink);
          prev = v;
        }
      }
      if (hot) for (const edge of [left - 2*u, left + w - 3*u]) rect(edge, base - u, 0, u, 3*u, ink);
      break;
    }
  }
}

// How much louder or quieter a source is than itself: the aimed-at one up, the rest down, and all as they were with
// nothing aimed at, or with the aim on something that has no gain to turn (a body's headphones).
export function sightMix(id) {
  if (!open || !hover || !hoverCan) return 1;
  return id === hover ? LIFT : DUCK;
}

// A gain for one voice to play through on its way to `out`, kept by its id; `sightDrop` when the voice is let go.
export function sightBus(audio, id, out) {
  const node = audio.createGain();
  node.gain.value = 1;
  node.connect(out);
  buses.set(id, { node, at: 1 });
  return node;
}
export function sightDrop(id) { buses.delete(id); forget(id); }

// (Only a gain that has changed is set: nothing is asked of the mixer while the sight is closed.)
function level() {
  for (const [id, b] of buses) {
    const want = sightMix(id);
    if (want === b.at) continue;
    b.at = want;
    const t = b.node.context?.currentTime;
    if (Number.isFinite(t)) b.node.gain.setTargetAtTime(want, t, .08);
    else b.node.gain.value = want;
  }
}
